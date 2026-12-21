! Source-independent documentation records. Indices into units are local to
! one source file; slot zero represents the external program-unit group.
module documentation
    use iso_fortran_env, only: int8
    use bulk_scanner, only: comment, newline, inactive_bit
    use preprocessing, only: macro_history
    use project, only: project_file, project_map, source_map, unit_model, summarize, visible
    use expansion, only: semantic_source
    use paths, only: lower
    use syntax, only: statement
    use symbols, only: entity_role, component_role, parameter_role, dummy_role, procedure_role
    use symbols, only: entity_ref, declared_entity
    use declarations, only: spelling
    implicit none
    private
    public :: document, unit_doc, extract, check_docs
    character(*), parameter :: lf=achar(10)

    type variable
        character(:), allocatable :: name, description, intent, origin
        character(16) :: category
        integer :: line
        integer :: role=0
        logical :: documented, is_pointer=.false.
    end type
    type unit_doc
        character(:), allocatable :: qualified, signature, summary, footer
        integer :: line=0, count=0
        logical :: documented=.false.
        type(variable), allocatable :: vars(:)
    end type
    type, extends(project_file) :: document
        type(unit_doc), allocatable :: notes(:)
    end type
    type remark
        integer :: gap,line,after_line
        character(:), allocatable :: raw
    end type
contains
    subroutine extract(view,history,ends,kinds,doc,ok)
        type(semantic_source), target, intent(in) :: view
        integer, intent(in) :: ends(:)
        type(macro_history), intent(in) :: history
        integer(int8), intent(in) :: kinds(:)
        type(document), intent(out) :: doc
        logical, intent(out) :: ok
        type(project_map) :: map
        type(document) :: header
        integer :: i,p

        call summarize(view,doc,ok,map,history)
        if (.not.ok) return
        call annotate(view,ends,kinds,map%source_map,doc)
        do i=1,size(map%headers)
            associate(part=>map%headers(i),idx=>map%headers(i)%idx)
                p=part%parent
                if (p==0) cycle
                call move_alloc(part%file%units,header%units)
                call annotate(idx%view,idx%ends(:idx%lexemes),idx%kinds(:idx%lexemes),part%map,header)
                call include_variables(history%includes(i)%path,header%notes(0),doc%units(p),doc%notes(p))
                deallocate(header%notes)
            end associate
        end do
    end subroutine

    subroutine annotate(view,ends,kinds,map,doc)
        type(semantic_source), target, intent(in) :: view
        integer, intent(in) :: ends(:)
        integer(int8), intent(in) :: kinds(:)
        type(source_map), target, intent(in) :: map
        type(statement), contiguous, pointer :: st(:)
        integer, contiguous, pointer :: owner(:)
        type(document), intent(inout) :: doc
        character, contiguous, pointer :: text(:)
        integer, contiguous, pointer :: lo(:),hi(:),hash(:),stmt(:)
        type(entity_ref) :: ref
        type(remark), allocatable :: notes(:)
        integer, allocatable :: lines(:),before(:),capacity(:)
        integer :: i,j,k,t,n,s,u,p,a,l,r,nt,line,offset,first,last,closing,site,after_line
        character(:), allocatable :: group,word,previous

        text=>view%text
        lo=>view%lo
        hi=>view%hi
        hash=>view%hash
        stmt=>view%stmt
        st=>map%st
        owner=>map%owner
        nt=stmt(size(stmt))
        allocate(lines(0:nt),before(0:nt+1),notes(count(kinds==comment)))
        ! before(t) counts comments before token t. Gap t is shared by
        ! the tail of t and the head of t+1, including the file boundaries.
        n=0
        t=0
        line=1
        offset=0
        site=1
        after_line=0
        before(0)=0
        lines(0)=0
        do i=1,size(ends)
            ! Generated tokens share the location of their source invocation.
            do while(t<nt)
                if (view%source_lo(t+1)>=ends(i)) exit
                t=t+1
                lines(t)=line
                before(t)=n
            end do
            if (t>0) then
                if (view%source_hi(t)==ends(i)) after_line=line
            end if
            if (kinds(i)==comment) then
                ! A comment inside a split token is not an outer remark.
                if (t>0) then
                    if (view%source_hi(t)>offset) then
                        offset=ends(i)
                        cycle
                    end if
                end if
                ! Internal comments remain in the physical invocation. Only
                ! its outer gaps supply documentation for generated entities.
                do while(site<=view%count)
                    if (view%expansions(site)%right>offset) exit
                    site=site+1
                end do
                if (site<=view%count) then
                    if (view%expansions(site)%left<=offset) then
                        offset=ends(i)
                        cycle
                    end if
                end if
                n=n+1
                notes(n)%gap=t
                notes(n)%line=line
                notes(n)%after_line=after_line
                notes(n)%raw=bytes(offset,ends(i))
            end if
            if (iand(kinds(i),inactive_bit-1_int8)==newline) line=line+1
            offset=ends(i)
        end do
        before(nt+1)=n
        n=ubound(doc%units,1)
        allocate(capacity(0:n),doc%notes(0:n))
        capacity=0
        do s=1,size(stmt)-1
            p=owner(st(s)%scope)
            if (allocated(st(s)%decl%entities)) then
                capacity(p)=capacity(p)+size(st(s)%decl%entities)
            else if (st(s)%tag=='d') then
                capacity(p)=capacity(p)+stmt(s+1)-stmt(s)
            end if
        end do
        do i=0,n
            allocate(doc%notes(i)%vars(capacity(i)))
        end do
        doc%notes(0)%qualified=''
        do s=size(stmt),ubound(st,1)
            u=owner(s)
            if (u==0) cycle
            associate(d=>doc%notes(u))
                d%qualified=doc%units(u)%name
                d%signature='program '//d%qualified
                d%summary=''
                d%footer=''
                d%line=lines(st(s)%code)
                d%documented=.true.
            end associate
        end do
        group=''
        do s=1,size(stmt)-1
            p=owner(st(s)%scope)
            first=stmt(s)+1
            last=stmt(s+1)
            a=st(s)%code
            if (a>last) cycle
            l=before(first-1)+1
            r=before(first)
            if (st(s)%kind=='block') cycle
            if (st(st(s)%scope)%kind=='block') then
                if (st(s)%kind=='declaration'.or.st(s)%kind=='use') cycle
            end if
            if (owner(s)>0) then
                group=''
                u=owner(s)
                closing=stmt(st(s)%closing)
                associate(d=>doc%notes(u),model=>doc%units(u))
                    d%line=lines(first)
                    d%qualified=model%name
                    if (model%parent>0) d%qualified=doc%notes(model%parent)%qualified//'::'//model%name
                    d%signature=''
                    previous=''
                    do j=first,last
                        word=token(j)
                        if (j>first.and.index(' ( ) [ ] , % = : ',' '//word//' ')==0.and. &
                            index(' ( [ % = : ',' '//previous//' ')==0) d%signature=d%signature//' '
                        d%signature=d%signature//word
                        previous=word
                    end do
                    call strip(l,r,d%summary)
                    call strip(before(closing)+1,before(closing+1),d%footer)
                    d%documented=leading(l,r,.true.).or.leading(before(closing)+1,before(closing+1),.true.)
                    do j=r+1,before(last+1)
                        if (index(notes(j)%raw,'!>')==1.or.notes(j)%line>notes(j)%after_line+1) exit
                        if (marked(j)) d%documented=.true.
                    end do
                    if (model%kind=='interface') then
                        call strip(before(last)+1,before(last+1),word)
                        d%documented=len_trim(d%summary//word)>0
                    end if
                end associate
                cycle
            end if
            associate(d=>doc%notes(p))
                select case(st(s)%kind)
                case ('declaration')
                    call variables(d)
                case ('procedure','generic','final')
                    if (doc%units(p)%kind/='type') cycle
                    j=a+1
                    do k=j,last
                        if (token(k)=='::'.or.spelling(text,lo,hi,k)=='procedure') j=k+1
                    end do
                    do k=j,last
                        if (hash(k)==0) cycle
                        if (k>j) then
                            if (token(k-1)/=',') cycle
                        end if
                        d%count=d%count+1
                        associate(v=>d%vars(d%count))
                            v%name=token(k)
                            v%category='binding'
                            if (st(s)%kind=='generic') v%category='generic-binding'
                            if (st(s)%kind=='final') v%category='final-binding'
                            v%line=lines(k)
                            v%description=''
                            v%intent=''
                            call strip(before(last)+1,before(last+1),word)
                            v%documented=leading(l,r,.false.).or.len_trim(word)>0
                        end associate
                        if (st(s)%kind=='generic') exit
                    end do
                end select
            end associate
        end do
    contains
        function bytes(x,y) result(value)
            integer, intent(in) :: x,y
            character(y-x) :: value
            value=transfer(text(x+1:y),value)
        end function
        function token(idx) result(value)
            integer, intent(in) :: idx
            character(hi(idx)-lo(idx)) :: value
            value=bytes(lo(idx),hi(idx))
        end function
        logical function marked(idx)
            integer, intent(in) :: idx
            associate(raw=>notes(idx)%raw)
                marked=.false.
                if (len(raw)<3.or.index(raw,'!>@')==1) return
                marked=index('!<>',raw(2:2))>0.and.len_trim(raw(3:))>0
            end associate
        end function
        logical function leading(x,y,scope)
            integer, intent(in) :: x,y
            logical, intent(in) :: scope
            integer :: h,previous_line
            logical :: backward
            leading=.false.
            backward=.false.
            previous_line=0
            do h=x,y
                if (notes(h)%line>previous_line+1.or.index(notes(h)%raw,'!>')==1) backward=.false.
                previous_line=notes(h)%line
                if (index(notes(h)%raw,'!<')==1) backward=.true.
                if (backward) cycle
                if (index(notes(h)%raw,'!>')==1) leading=marked(h)
                if (index(notes(h)%raw,'!!')/=1.or..not.marked(h)) cycle
                if (scope.and.notes(h)%line>notes(h)%after_line) leading=.true.
            end do
        end function
        subroutine strip(x,y,value)
            integer, intent(in) :: x,y
            character(:), allocatable, intent(out) :: value
            integer :: h,m,prev
            value=''
            prev=0
            do h=x,y
                associate(raw=>notes(h)%raw)
                    if (len(raw)<2) cycle
                    if (index('!<>',raw(2:2))==0) cycle
                    if (prev>0) then
                        if (notes(h)%line>prev+1.and.len(value)>0) then
                            if (value(len(value):)/=lf) value=value//lf
                        end if
                        value=value//lf
                    end if
                    prev=notes(h)%line
                    m=3
                    if (index(raw(3:),' ')==1) m=4
                    value=value//raw(m:)
                end associate
            end do
        end subroutine
        subroutine variables(d)
            type(unit_doc), intent(inout) :: d
            integer :: h,q,x,y,z,base,start,finish
            logical :: shared
            character(:), allocatable :: intent
            associate(decl=>st(s)%decl)
                do h=l,r
                    if (index(notes(h)%raw,'!>@}')==1) group=''
                    if (index(notes(h)%raw,'!>@{')==1) then
                        call strip(h,r,group)
                        group=group(3:)
                        if (index(group,' ')==1) group=group(2:)
                    end if
                end do
                shared=leading(l,r,.false.).or.len_trim(group)>0
                intent=''
                do h=1,size(decl%attributes)
                    x=decl%attributes(h)%first
                    select case(spelling(text,lo,hi,x))
                    case ('intent')
                        do q=x+2,decl%attributes(h)%last-1
                            intent=intent//token(q)
                        end do
                    end select
                end do
                base=d%count
                do h=1,size(decl%entities)
                    ref=declared_entity(st,s,h)
                    x=ref%name
                    y=min(last,decl%entities(h)%tokens%last+1)
                    d%count=d%count+1
                    associate(v=>d%vars(d%count))
                        v%name=token(x)
                        v%line=lines(x)
                        v%role=entity_role(text,lo,hi,hash,st,map%args,ref)
                        v%is_pointer=decl%is_pointer
                        v%intent=intent
                        call categorize(v,doc%units(p)%kind)
                        start=before(x)+1
                        finish=before(y+1)
                        call strip(start,finish,v%description)
                        if (len(v%description)==0.or.index(v%description,'@{')>0.or.index(v%description,'@}')>0) &
                            v%description=group
                        v%documented=shared
                        do q=start,finish
                            z=notes(q)%gap
                            if (index(notes(q)%raw,'!>')==1.or.notes(q)%line>notes(q)%after_line+1) exit
                            if (.not.marked(q)) cycle
                            v%documented=.true.
                            if (z<decl%entities(h)%tokens%last) cycle
                            do x=base+1,d%count-1
                                if (d%vars(x)%line==lines(z).or.(z==last.and.notes(q)%line>notes(q)%after_line)) &
                                    d%vars(x)%documented=.true.
                            end do
                        end do
                    end associate
                end do
                ! The legacy renderer shares the last description. Presence
                ! checks above deliberately retain more precise ownership.
                do h=base+1,d%count-1
                    if (len(d%vars(h)%description)==0) d%vars(h)%description=d%vars(d%count)%description
                end do
            end associate
        end subroutine
    end subroutine

    subroutine categorize(v,owner)
        type(variable), intent(inout) :: v
        character(*), intent(in) :: owner
        v%category='local'
        select case(v%role)
        case (dummy_role)
            v%category='argument'
        case (component_role)
            v%category='component'
        case default
            if (owner/='module') return
            ! Module procedure pointers are documented as data.
            v%category='variable'
            if (v%role==procedure_role.and..not.v%is_pointer) v%category='procedure'
        end select
    end subroutine

    subroutine include_variables(path,header,model,parent)
        character(*), intent(in) :: path
        type(unit_doc), intent(in) :: header
        type(unit_model), intent(in) :: model
        type(unit_doc), intent(inout) :: parent
        type(variable), allocatable :: merged(:)
        integer :: k,n
        n=header%count
        if (n==0) return
        allocate(merged(parent%count+n))
        merged(:parent%count)=parent%vars(:parent%count)
        merged(parent%count+1:)=header%vars(:n)
        do k=parent%count+1,size(merged)
            associate(v=>merged(k))
                v%origin=path
                if (model%kind=='type') v%role=component_role
                if (model%args%has(lower(v%name))) v%role=dummy_role
                call categorize(v,model%kind)
            end associate
        end do
        call move_alloc(merged,parent%vars)
        parent%count=parent%count+n
    end subroutine

    subroutine check_docs(doc,path,strict,arguments,total,deferred)
        use paths, only: exclusions
        type(exclusions), intent(in) :: deferred
        type(document), intent(in) :: doc
        character(*), intent(in) :: path
        logical, intent(in) :: strict,arguments
        integer, intent(inout) :: total
        type issue
            integer :: line
            character(:), allocatable :: name,kind,source
        end type
        type(issue), allocatable :: issues(:)
        integer :: i,j,k,n
        n=0
        do i=1,ubound(doc%units,1)
            n=n+1+doc%notes(i)%count+doc%units(i)%args%n
        end do
        allocate(issues(n))
        n=0
        do i=1,ubound(doc%units,1)
            associate(d=>doc%notes(i),model=>doc%units(i))
                if (.not.d%documented.and.len(model%name)>0) then
                    if (strict.or.model%kind=='interface'.or.(model%kind=='type'.and..not.model%abstract)) &
                        call missing(d%line,trim(model%kind),d%qualified)
                end if
                do j=1,d%count
                    associate(v=>d%vars(j))
                        if (v%documented.or.v%category=='local') cycle
                        if (v%category=='argument'.and..not.arguments) cycle
                        if (.not.strict) then
                            if (v%category=='procedure'.or.v%category=='binding'.or.v%category=='final-binding') cycle
                            if (v%role==parameter_role.and.model%kind=='module'.and..not.visible(model,lower(v%name))) cycle
                        end if
                        call missing(v%line,trim(v%category),d%qualified//'::'//v%name,v%origin)
                    end associate
                end do
                if (.not.arguments) cycle
                args: do j=1,model%args%n
                    do k=1,d%count
                        if (lower(d%vars(k)%name)==model%args%list(j)%value) cycle args
                    end do
                    call missing(d%line,'argument',d%qualified//'::'//model%args%list(j)%value)
                end do args
            end associate
        end do
        do i=1,n
            print '(a,i0,a)',issues(i)%source//':',issues(i)%line, &
                ': missing-documentation: '//issues(i)%kind//' '//issues(i)%name
        end do
        total=total+n
    contains
        subroutine missing(line,kind,name,origin)
            integer, intent(in) :: line
            character(*), intent(in) :: kind,name
            character(*), optional, intent(in) :: origin
            integer :: pos
            if (present(origin).and..not.strict) then
                if (deferred%matches(origin)) return
            end if
            pos=n+1
            do while(pos>1)
                if (issues(pos-1)%line<line) exit
                if (issues(pos-1)%line==line.and.issues(pos-1)%name<=name) exit
                issues(pos)=issues(pos-1)
                pos=pos-1
            end do
            issues(pos)=issue(line,name,kind,path)
            if (present(origin)) issues(pos)%source=origin
            n=n+1
        end subroutine
    end subroutine
end module
