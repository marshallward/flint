module tagging
    use iso_fortran_env, only: output_unit
    use syntax
    use declarations, only: span
    use expansion, only: semantic_source
    use expression_regions, only: region_list, collect_regions
    use expressions, only: expression_tree, read_expression, bind_references, node_label, name_node, literal_node, &
                           reference_node, keyword_node, control_node, defined_unary, defined_binary
    use symbols, only: local_names, data_binding, procedure_binding
    implicit none
    private
    public :: tag_source, quoted
contains
    function quoted(path) result(value)
        character(*), intent(in) :: path
        character(:), allocatable :: value
        integer :: j, pos
        allocate(character(6*len(path)+2) :: value)
        value(1:1) = '"'
        pos = 2
        do j = 1,len(path)
            select case (path(j:j))
            case ('"',achar(92))
                value(pos:pos+1) = achar(92)//path(j:j)
                pos = pos+2
            case (achar(0):achar(31))
                write(value(pos:pos+5),'(a,z4.4)') achar(92)//'u',iachar(path(j:j))
                pos = pos+6
            case default
                value(pos:pos) = path(j:j)
                pos = pos+1
            end select
        end do
        value = value(:pos-1)//'"'
    end function

    subroutine tag_source(json,expressions,trees,path,text,lo,hi,stmt,view)
        logical, intent(in) :: json,expressions,trees
        type(semantic_source), intent(in) :: view
        character(*), intent(in) :: path
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),stmt(:)
        type(statement), allocatable :: items(:)
        type(region_list) :: regions
        type(expression_tree) :: tree
        type(local_names) :: names
        character(6), parameter :: slots(3)=[character(6)::'lower','upper','stride']
        character(:), allocatable :: json_path
        integer :: s,i,j,line,left,right,first,last,used,exp,u,scope,main
        character(65536) :: buffer
        character :: marker

        call classify(view%text,view%lo,view%hi,view%hash,view%stmt,view%units,items)
        if (trees) call names%build(items,view%hash)
        if (json) json_path=quoted(path)
        u=1
        main=0
        exp=1
        line = 1
        used = 0
        i = 1
        left = 1
        do s = 1,size(stmt)-1
            first = stmt(s)+1
            last = stmt(s+1)
            do while (i <= lo(first))
                if (eol(i)) then
                    call skip_crlf(i)
                    line = line+1
                    ! A preceding continued statement may already have
                    ! consumed the start of this physical line.
                    left = max(left,i+1)
                end if
                i = i+1
            end do
            if (expressions) call collect_regions(view,s,items(s),regions)
            if (json) then
                call record()
                cycle
            else if (expressions) then
                call show_regions()
                cycle
            end if
            ! Keep intervening comments and disabled lines. A semicolon
            ! between two statements on one line goes with the second.
            right = size(text)
            if (s < size(stmt)-1) then
                right = lo(last+1)
                do while (right > hi(last))
                    if (eol(right)) exit
                    right = right-1
                end do
            end if
            if (eol(right)) then
                if (text(right) == achar(10) .and. right > 1) then
                    if (text(right-1) == achar(13)) right = right-1
                end if
                right = right-1
            end if
            marker = items(s)%tag
            j = left
            do while (j <= right)
                if (eol(j)) then
                    call show_line(left,j-1,marker)
                    call skip_crlf(j)
                    left = j+1
                    marker = ' '
                end if
                j = j+1
            end do
            call show_line(left,right,marker)
            left = right+1
        end do
        if (used > 0) print '(a)',buffer(:used-1)
    contains
        subroutine show_line(a,b,tag)
            integer, intent(in) :: a,b
            character, intent(in) :: tag
            character(*), parameter :: separator = '│ '
            integer, parameter :: prefix = 1+len(separator)
            integer :: length,k
            ! Batch complete lines. The record terminator supplies the final LF.
            length = prefix+(b-a+1)+1
            if (used+length > len(buffer)) then
                if (used > 0) print '(a)',buffer(:used-1)
                used = 0
                if (length > len(buffer)) then
                    print '(3a)',tag,separator,transfer(text(a:b),repeat(' ',b-a+1))
                    return
                end if
            end if
            buffer(used+1:used+prefix) = tag//separator
            used = used+prefix
            do k = a,b
                used = used+1
                buffer(used:used) = text(k)
            end do
            used = used+1
            buffer(used:used) = achar(10)
        end subroutine

        logical function eol(k)
            integer, intent(in) :: k
            eol = text(k) == achar(10) .or. text(k) == achar(13)
        end function

        subroutine skip_crlf(k)
            integer, intent(inout) :: k
            if (text(k) == achar(13) .and. k < size(text)) then
                if (text(k+1) == achar(10)) k = k+1
            end if
        end subroutine

        subroutine offsets(range)
            type(span), intent(in) :: range
            write(output_unit,'(a,i0,a,i0,a)',advance='no') '[',view%source_lo(range%first),',',view%source_hi(range%last),']'
        end subroutine

        function token(t) result(word)
            integer, intent(in) :: t
            character(view%hi(t)-view%lo(t)) :: word
            word=transfer(view%text(view%lo(t)+1:view%hi(t)),word)
        end function

        subroutine show_regions()
            integer :: k,t
            if (json) write(output_unit,'(a)',advance='no') &
                ',"expression_coverage":"'//trim(regions%coverage)//'","expressions":['
            do k=1,regions%count
                associate(r=>regions%items(k)%tokens,role=>regions%items(k)%role)
                    if (trees) then
                        call read_expression(view,r,tree)
                        call bind_references(view,tree,items,items(s)%scope,names)
                    end if
                    if (json) then
                        if (k>1) write(output_unit,'(a)',advance='no') ','
                        write(output_unit,'(a,i0,a,i0,a)',advance='no') '{"role":"'//trim(role)// &
                            '","first":',r%first,',"last":',r%last,',"span":'
                        call offsets(r)
                        write(output_unit,'(a)',advance='no') ',"tokens":['
                        do t=r%first,r%last
                            if (t>r%first) write(output_unit,'(a)',advance='no') ','
                            write(output_unit,'(a)',advance='no') quoted(token(t))
                        end do
                        write(output_unit,'(a)',advance='no') ']'
                        if (trees) call tree_record()
                        write(output_unit,'(a)',advance='no') '}'
                    else
                        write(output_unit,'(a,i0,3a)',advance='no') path//':',line,': ',trim(role),':'
                        if (trees.and.tree%root/=0) then
                            call print_tree()
                        else
                            if (trees) write(output_unit,'(a)',advance='no') ' ['//trim(tree%status)//']'
                            do t=r%first,r%last
                                write(output_unit,'(2a)',advance='no') ' ',token(t)
                            end do
                        end if
                        write(output_unit,'()')
                    end if
                end associate
            end do
            if (json) write(output_unit,'(a)',advance='no') ']'
        end subroutine

        function binding(i) result(label)
            integer, intent(in) :: i
            character(10) :: label
            select case(tree%nodes(i)%binding)
            case (data_binding)
                label='data'
            case (procedure_binding)
                label='procedure'
            case default
                label='unresolved'
            end select
        end function

        ! Walk parent links instead of recursing down long left-associative chains.
        subroutine print_tree()
            integer :: i,t
            i=tree%root
            write(output_unit,'(a)',advance='no') ' '
            do
                associate(n=>tree%nodes(i))
                    if (n%slot/=0) write(output_unit,'(a)',advance='no') trim(slots(n%slot))//'='
                    select case(n%kind)
                    case (name_node,literal_node)
                        do t=n%first,n%last
                            write(output_unit,'(a)',advance='no') token(t)
                        end do
                    case default
                        write(output_unit,'(a)',advance='no') trim(node_label(n%kind))
                        select case(n%kind)
                        case (keyword_node,control_node,defined_unary,defined_binary)
                            write(output_unit,'(a)',advance='no') '['//token(n%token)//']'
                        case (reference_node)
                            if (n%binding/=0) write(output_unit,'(a)',advance='no') '['//trim(binding(i))//']'
                        end select
                        write(output_unit,'(a)',advance='no') '('
                        if (n%child/=0) then
                            i=n%child
                            cycle
                        end if
                        write(output_unit,'(a)',advance='no') ')'
                    end select
                end associate
                do while(tree%nodes(i)%next==0)
                    i=tree%nodes(i)%parent
                    if (i==0) return
                    write(output_unit,'(a)',advance='no') ')'
                end do
                i=tree%nodes(i)%next
                write(output_unit,'(a)',advance='no') ', '
            end do
        end subroutine

        subroutine tree_record()
            integer :: i,c
            write(output_unit,'(a)',advance='no') ',"parse":"'//trim(tree%status)//'"'
            if (tree%root==0) return
            write(output_unit,'(a,i0,a)',advance='no') ',"tree":{"root":',tree%root,',"nodes":['
            do i=1,tree%count
                associate(n=>tree%nodes(i))
                    if (i>1) write(output_unit,'(a)',advance='no') ','
                    write(output_unit,'(a,i0,a,i0,a,i0)',advance='no') '{"kind":"'//trim(node_label(n%kind))// &
                        '","first":',n%first,',"last":',n%last,',"token":',n%token
                    if (n%kind==reference_node) write(output_unit,'(a)',advance='no') ',"binding":"'//trim(binding(i))//'"'
                    if (n%slot/=0) write(output_unit,'(a)',advance='no') ',"slot":"'//trim(slots(n%slot))//'"'
                    c=n%child
                    write(output_unit,'(a)',advance='no') ',"children":['
                    do while(c/=0)
                        if (c/=n%child) write(output_unit,'(a)',advance='no') ','
                        write(output_unit,'(i0)',advance='no') c
                        c=tree%nodes(c)%next
                    end do
                    write(output_unit,'(a)',advance='no') ']}'
                end associate
            end do
            write(output_unit,'(a)',advance='no') ']}'
        end subroutine

        subroutine record()
            integer :: t,k,start
            associate(item => items(s))
                ! Negative scope ids point to the first statement of a
                ! headerless main, even if that statement opens a scope.
                if (u<=size(view%units)) then
                    if (view%units(u)%first==s) then
                        if (view%units(u)%keyword==0) main=s
                        u=u+1
                    end if
                end if
                scope=item%scope
                if (scope>=size(stmt)) scope=-main
                write(output_unit,'(a,i0,a,i0,a,i0,a)',advance='no') &
                    '{"path":'//json_path//',"statement":',s,',"line":',line,',"scope":',scope, &
                    ',"tag":"'//item%tag//'","kind":"'//trim(item%kind)//'","span":'
                write(output_unit,'(a,i0,a,i0,a)',advance='no') '[',lo(first),',',hi(last),']'
                if (item%parent/=item%scope) write(output_unit,'(a,i0)',advance='no') ',"construct":',item%parent
                if (main==s) write(output_unit,'(a,i0,a)',advance='no') &
                    ',"implicit_program":{"closing":',items(item%scope)%closing,'}'
                start=exp
                do while(exp<=view%count)
                    associate(site=>view%expansions(exp))
                        if (site%statement/=s) exit
                        if (start==exp) write(output_unit,'(a)',advance='no') ',"expansions":['
                        if (start/=exp) write(output_unit,'(a)',advance='no') ','
                        write(output_unit,'(a,i0,a,i0,a)',advance='no') '{"span":[',site%left,',',site%right,'],'
                        if (site%opaque) write(output_unit,'(a)',advance='no') '"opaque":true,'
                        write(output_unit,'(a)',advance='no') '"tokens":['
                        do t=site%first,site%last
                            if (t>site%first) write(output_unit,'(a)',advance='no') ','
                            write(output_unit,'(a)',advance='no') quoted(token(t))
                        end do
                        write(output_unit,'(a)',advance='no') ']}'
                    end associate
                    exp=exp+1
                end do
                if (exp>start) write(output_unit,'(a)',advance='no') ']'
                t = item%name
                if (t > 0) then
                    if (view%hash(t) /= 0) write(output_unit,'(a)',advance='no') ',"name":'//quoted(token(t))
                end if
                if (item%closing > 0) write(output_unit,'(a,i0)',advance='no') ',"closing":',item%closing
                if (allocated(item%decl)) then
                  associate(d=>item%decl)
                    write(output_unit,'(a)',advance='no') ',"type":'
                    call offsets(d%spec)
                    write(output_unit,'(a)',advance='no') ',"attributes":['
                    do k = 1,size(d%attributes)
                        if (k > 1) write(output_unit,'(a)',advance='no') ','
                        call offsets(d%attributes(k))
                    end do
                    write(output_unit,'(a)',advance='no') '],"entities":['
                    do k = 1,size(d%entities)
                        if (k > 1) write(output_unit,'(a)',advance='no') ','
                        t = d%entities(k)%tokens%first
                        write(output_unit,'(a)',advance='no') '{"name":'//quoted(token(t))//',"span":'
                        call offsets(d%entities(k)%tokens)
                        if (d%entities(k)%initialization%first > 0) then
                            write(output_unit,'(a)',advance='no') ',"initialization":'
                            call offsets(d%entities(k)%initialization)
                        end if
                        write(output_unit,'(a)',advance='no') '}'
                    end do
                    write(output_unit,'(a)',advance='no') ']'
                  end associate
                end if
            end associate
            if (expressions) call show_regions()
            print '(a)', '}'
        end subroutine
    end subroutine
end module
