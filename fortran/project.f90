! Per-file semantic summaries own their strings, independent of source
! buffers. The linked index borrows summaries and groups externals in slot 1.
module project
    use iso_fortran_env, only: error_unit
    use bulk_scanner, only: lower
    use preprocessing, only: string, macro_history
    use frontend, only: source_index, index_buffer
    use expansion, only: semantic_source
    use syntax, only: statement, classify, intrinsic_name
    use declarations, only: spelling, group_end, span
    use symbols, only: argument_lists, entity_ref, local_names
    implicit none
    private
    public :: project_file, unit_model, project_unit, summarize, collect_project, published
    public :: names, visible, sort_names, project_map, source_map, call_ref
    ! Optional source correspondence for consumers attaching annotations.
    type source_map
        type(statement), allocatable :: st(:)
        type(span), allocatable :: args(:)
        integer, allocatable :: owner(:)
    end type
    type names
        type(string), allocatable :: list(:)
        integer :: n=0
    contains
        procedure :: add, has
    end type
    type unit_model
        character(:), allocatable :: name, host
        character(16) :: kind
        integer :: parent=0
        logical :: abstract=.false., default_public=.true., body=.false.
        type(names) :: args, exports, hidden, specifics, candidates, uses, imports
        type(names) :: objects, externals, intrinsics
    end type
    type project_file
        type(unit_model), allocatable :: units(:)
    end type
    type header_map
        integer :: parent=0
        type(source_index) :: idx
        type(project_file) :: file
        type(source_map) :: map
    end type
    type, extends(source_map) :: project_map
        type(header_map), allocatable :: headers(:)
    end type
    type call_ref
        character(:), allocatable :: label, origin, remote
        integer :: target=0
        logical :: ambiguous=.false.
    end type
    type project_unit
        type(unit_model), pointer :: unit=>null()
        type(call_ref), allocatable :: calls(:)
        integer, allocatable :: specifics(:)
        integer :: file=0, local=0
        character(:), allocatable :: key
        ! Root is the containing module, submodule or external group.
        ! Parent follows host association, including across module roots.
        integer :: parent=0,root=0
        integer :: first_child=0, next_sibling=0
    end type
contains
    logical function has(self,name)
        class(names), intent(in) :: self
        character(*), intent(in) :: name
        integer :: i
        has=.true.
        do i=1,self%n
            if (self%list(i)%value == name) return
        end do
        has=.false.
    end function

    subroutine add(self,name)
        class(names), intent(inout) :: self
        character(*), intent(in) :: name
        type(string), allocatable :: more(:)
        if (self%has(name)) return
        if (.not.allocated(self%list)) allocate(self%list(4))
        if (size(self%list)==self%n) then
            allocate(more(2*self%n))
            more(:self%n)=self%list
            call move_alloc(more,self%list)
        end if
        self%n=self%n+1
        self%list(self%n)%value=name
    end subroutine

    subroutine sort_names(items)
        type(names), intent(inout) :: items
        integer :: i,j
        character(:), allocatable :: tmp
        do i=2,items%n
            call move_alloc(items%list(i)%value,tmp)
            j=i
            do while(j>1)
                if (items%list(j-1)%value<=tmp) exit
                call move_alloc(items%list(j-1)%value,items%list(j)%value)
                j=j-1
            end do
            call move_alloc(tmp,items%list(j)%value)
        end do
    end subroutine

    logical function visible(unit,key)
        type(unit_model), intent(in) :: unit
        character(*), intent(in) :: key
        visible=unit%exports%has(key).or.(unit%default_public.and..not.unit%hidden%has(key))
    end function

    subroutine summarize(view,file,ok,map,history)
        type(semantic_source), intent(in) :: view
        class(project_file), intent(out) :: file
        logical, intent(out) :: ok
        type(project_map), optional, intent(out) :: map
        type(macro_history), optional, intent(in) :: history
        type(project_map) :: work
        integer :: i,s,p,n

        call summarize_source(view,file,ok,work%source_map)
        if (.not.ok) return
        n=0
        if (present(history)) n=history%included
        allocate(work%headers(n))
        do i=1,n
            associate(h=>history%includes(i),part=>work%headers(i),st=>work%st)
                ! The next statement (including END) identifies the owner.
                do s=1,size(view%stmt)-1
                    if (view%stmt(s)==view%stmt(s+1)) cycle
                    if (view%source_lo(view%stmt(s)+1)>=h%offset) exit
                end do
                if (s>=size(view%stmt)) cycle
                if (st(st(s)%scope)%kind=='block') cycle
                p=work%owner(st(s)%scope)
                if (p==0) cycle
                call index_buffer(h%path,h%text,part%idx,ok,standard=.false.,physical_units=.false.,mask=h%mask,macros=h%macros)
                if (.not.ok) return
                if (part%idx%statements==0) cycle
                call summarize_source(part%idx%view,part%file,ok,part%map)
                if (.not.ok) return
                part%parent=p
                associate(d=>file%units(p),included=>part%file%units(0))
                    call merge_names(d%objects,included%objects)
                    call merge_names(d%externals,included%externals)
                    call merge_names(d%intrinsics,included%intrinsics)
                    call merge_names(d%exports,included%exports)
                    call merge_names(d%hidden,included%hidden)
                end associate
            end associate
        end do
        if (present(map)) then
            call move_alloc(work%headers,map%headers)
            call move_alloc(work%st,map%st)
            call move_alloc(work%args,map%args)
            call move_alloc(work%owner,map%owner)
        end if
    contains
        subroutine merge_names(dest,src)
            type(names), intent(inout) :: dest
            type(names), intent(in) :: src
            integer :: j
            do j=1,src%n
                call dest%add(src%list(j)%value)
            end do
        end subroutine
    end subroutine

    subroutine summarize_source(view,file,ok,map)
        type(semantic_source), target, intent(in) :: view
        class(project_file), intent(inout) :: file
        logical, intent(out) :: ok
        type(source_map), intent(out) :: map
        type(statement), allocatable :: st(:)
        type(span), allocatable :: args(:)
        type(local_names) :: locals
        type(names), allocatable :: seen(:)
        integer, allocatable :: owner(:)
        character, contiguous, pointer :: text(:)
        integer, contiguous, pointer :: lo(:),hi(:),hash(:),stmt(:)
        integer :: n,s,p,a,b,j,k,last
        character(:), allocatable :: word,key
        logical :: in_block

        ok=.false.
        text=>view%text
        lo=>view%lo
        hi=>view%hi
        hash=>view%hash
        stmt=>view%stmt
        call classify(text,lo,hi,hash,stmt,view%units,st)
        call argument_lists(text,lo,hi,stmt,st,args)
        call locals%build(st,hash)
        allocate(owner(0:ubound(st,1)),source=0)
        n=0
        do s=1,size(stmt)-1
            if (st(s)%kind=='block') then
                owner(s)=owner(st(s)%scope)
            else if (st(s)%name>0.or.st(s)%kind=='interface') then
                if (st(s)%closing==0) return
                n=n+1
                owner(s)=n
            end if
        end do
        allocate(file%units(0:n),seen(0:n))
        file%units(0)%name='External'
        file%units(0)%kind='external'
        do s=1,size(stmt)-1
            p=owner(st(s)%scope)
            last=stmt(s+1)
            a=st(s)%code
            if (a>last.or.st(s)%kind=='block') cycle
            in_block=st(st(s)%scope)%kind=='block'
            if (owner(s)>0) then
                associate(d=>file%units(owner(s)))
                    d%parent=p
                    d%kind=st(s)%kind
                    d%name=''
                    b=st(s)%name
                    if (b>0) d%name=token(b)
                    if (d%kind=='submodule') then
                        d%host=lower(token(a+2))
                        d%name=token(a+2)//'@'//d%name
                        if (last==a+6) d%host=d%host//'@'//lower(token(a+4))
                    end if
                    d%abstract=spelling(text,lo,hi,a)=='abstract'
                    if (d%kind=='type') then
                        do j=a+1,b-1
                            if (spelling(text,lo,hi,j)=='abstract') d%abstract=.true.
                        end do
                    end if
                    if (d%kind=='interface'.and.b>0) then
                        do j=b+1,last
                            d%name=d%name//token(j)
                        end do
                    end if
                    if (file%units(p)%kind=='interface') then
                        d%body=.true.
                        d%abstract=file%units(p)%abstract
                        call file%units(p)%specifics%add(lower(d%name))
                        d%parent=file%units(p)%parent
                    end if
                    if (args(s)%first>0) then
                        do j=args(s)%first,args(s)%last
                            if (hash(j)/=0) call d%args%add(lower(token(j)))
                        end do
                    end if
                end associate
                cycle
            end if
            associate(d=>file%units(p))
                select case(st(s)%kind)
                case ('public','private')
                    if (a==last) d%default_public=st(s)%kind=='public'
                    do j=a+1,last
                        if (hash(j)==0) cycle
                        if (st(s)%kind=='public') then
                            call d%exports%add(lower(token(j)))
                        else
                            call d%hidden%add(lower(token(j)))
                        end if
                    end do
                case ('use')
                    if (in_block) cycle
                    j=a+1
                    if (j>last) cycle
                    if (token(j)==',') then
                        if (j+2>last) cycle
                        if (spelling(text,lo,hi,j+1)=='intrinsic') cycle
                        j=j+2
                    end if
                    if (token(j)=='::') j=j+1
                    if (j>last) cycle
                    if (hash(j)==0) cycle
                    key=lower(token(j))
                    k=j+2
                    if (k<=last) then
                        if (spelling(text,lo,hi,k)=='only') then
                            k=k+2
                        else
                            call d%uses%add(key)
                        end if
                    else
                        call d%uses%add(key)
                    end if
                    do while(k<=last)
                        if (hash(k)/=0) then
                            word=lower(token(k))
                            if (k+2<=last) then
                                if (token(k+1)=='=>') k=k+2
                            end if
                            call d%imports%add(word//':'//key//':'//lower(token(k)))
                        end if
                        k=k+1
                    end do
                case ('declaration')
                    if (.not.in_block) call declare(d)
                case ('procedure','generic','final')
                    if (d%kind/='interface') cycle
                    j=a+1
                    do k=j,last
                        if (token(k)=='::'.or.spelling(text,lo,hi,k)=='procedure') j=k+1
                    end do
                    do k=j,last
                        if (hash(k)==0) cycle
                        if (k>j) then
                            if (token(k-1)/=',') cycle
                        end if
                        call d%specifics%add(lower(token(k)))
                    end do
                case default
                    if (st(s)%tag=='X'.and..not.in_block) then
                        select case(spelling(text,lo,hi,a))
                        case ('external','intrinsic')
                            do j=a+1,last
                                if (hash(j)==0) cycle
                                if (spelling(text,lo,hi,a)=='external') then
                                    call d%externals%add(lower(token(j)))
                                else
                                    call d%intrinsics%add(lower(token(j)))
                                end if
                            end do
                        end select
                    end if
                    if (index('EeC',st(s)%tag)==0.or.st(s)%kind=='format') cycle
                    call candidates(d)
                end select
            end associate
        end do
        do j=1,n
            call sort_names(file%units(j)%candidates)
        end do
        call move_alloc(st,map%st)
        call move_alloc(args,map%args)
        call move_alloc(owner,map%owner)
        ok=.true.
    contains
        function token(idx) result(value)
            integer, intent(in) :: idx
            character(hi(idx)-lo(idx)) :: value
            value=transfer(text(lo(idx)+1:hi(idx)),value)
        end function

        subroutine declare(d)
            type(unit_model), intent(inout) :: d
            integer :: h
            character(16) :: access,attr
            logical :: external,intrinsic
            access=''
            external=.false.
            intrinsic=.false.
            associate(decl=>st(s)%decl)
                do h=1,size(decl%attributes)
                    attr=spelling(text,lo,hi,decl%attributes(h)%first)
                    if (attr=='public'.or.attr=='private') access=attr
                    if (attr=='external') external=.true.
                    if (attr=='intrinsic') intrinsic=.true.
                end do
                do h=1,size(decl%entities)
                    key=lower(token(decl%entities(h)%tokens%first))
                    if (access=='public') call d%exports%add(key)
                    if (access=='private') call d%hidden%add(key)
                    if (external) then
                        call d%externals%add(key)
                    else if (intrinsic) then
                        call d%intrinsics%add(key)
                    else
                        ! Both data and indirect procedure bindings shadow
                        ! a same-named global procedure.
                        call d%objects%add(key)
                    end if
                end do
            end associate
        end subroutine

        subroutine candidates(d)
            type(unit_model), intent(inout) :: d
            type(entity_ref) :: ref
            integer :: t,action
            action=0
            if (st(s)%kind=='call') action=a
            if (st(s)%action>0) then
                if (spelling(text,lo,hi,st(s)%action)=='call') action=st(s)%action
            end if
            word=spelling(text,lo,hi,a)
            do t=a+1,last
                if (hash(t)==0) cycle
                if (t==last) then
                    if (t/=action+1) cycle
                else if (token(t+1)/='(') then
                    cycle
                end if
                if (text(lo(t-1)+1)=='%') cycle
                if (in_block) then
                    ref=locals%find(text,lo,hi,hash,t,st(s)%scope,host=.true.)
                    if (st(ref%scope)%kind=='block'.and..not.ref%callable) cycle
                end if
                key=lower(token(t))
                if (keyword_group(t,key,word).or.seen(p)%has(key)) cycle
                call seen(p)%add(key)
                call d%candidates%add(token(t))
            end do
        end subroutine

        logical function keyword_group(t,name,initial) result(keyword)
            integer, intent(in) :: t
            character(*), intent(in) :: name,initial
            integer :: h,action
            keyword=.false.
            select case(name)
            case ('if')
                keyword=initial=='else'.and.t==a+1
            case ('case','type')
                keyword=initial=='select'.and.t==a+1
            case ('is')
                keyword=(initial=='type'.or.initial=='class').and.t==a+1
            case ('while','concurrent')
                if (initial/='do') return
                do h=a+1,t-1
                    if (verify(token(h),'0123456789,')/=0) return
                end do
                keyword=.true.
            case default
                action=a
                if (st(s)%action>0) action=st(s)%action
                if (t==action) then
                    select case(name)
                    case ('read','write','open','close','inquire','backspace','rewind','endfile','flush','wait','allocate')
                        keyword=.true.
                    end select
                else if (t==action+2.and.spelling(text,lo,hi,action)=='allocate') then
                    h=group_end(text,lo,hi,t+1,last)
                    if (h>0.and.h<last) keyword=token(h+1)=='::'
                end if
            end select
        end function
    end subroutine

    subroutine collect_project(files,external,entries,ok)
        class(project_file), target, intent(in) :: files(:)
        type(unit_model), target, intent(out) :: external
        type(project_unit), allocatable, intent(out) :: entries(:)
        logical, intent(out) :: ok
        integer :: f,i,j,k,n,base
        ok=.false.
        external%name='External'
        external%kind='external'
        n=1
        do f=1,size(files)
            n=n+ubound(files(f)%units,1)
        end do
        allocate(entries(n))
        entries(1)%unit=>external
        entries(1)%key='External'
        n=1
        do f=1,size(files)
            base=n
            do i=1,ubound(files(f)%units,1)
                n=n+1
                entries(n)%unit=>files(f)%units(i)
                associate(e=>entries(n),d=>files(f)%units(i))
                    e%file=f
                    e%local=i
                    e%key=lower(d%name)
                    if (d%kind=='module'.or.d%kind=='submodule') then
                        if (module_index(entries(:n-1),e%key)/=0) then
                            write(error_unit,'(a)') 'Duplicate module: '//d%name
                            return
                        end if
                        e%root=n
                        cycle
                    end if
                    if (d%abstract.and.d%kind/='type') cycle
                    if (d%kind=='interface'.and.(len(d%name)==0.or.d%specifics%n==0)) cycle
                    e%parent=base+d%parent
                    if (d%parent==0) then
                        e%parent=1
                        entries(1)%root=1
                    end if
                    e%root=entries(e%parent)%root
                end associate
            end do
        end do
        ! A submodule can precede its host in traversal order.
        do i=2,n
            if (.not.allocated(entries(i)%unit%host)) cycle
            j=module_index(entries,entries(i)%unit%host)
            if (j==0) cycle
            k=j
            do while(k>1)
                if (k==i) then
                    write(error_unit,'(a)') 'Cyclic submodule ancestry: '//entries(i)%key
                    return
                end if
                k=entries(k)%parent
            end do
            entries(i)%parent=j
        end do
        ! Keep source order, including for the noncontiguous external
        ! group. Failed lookups need only visit the actual children.
        do i=n,2,-1
            j=entries(i)%parent
            if (j==0.or.entries(i)%root==0.or.entries(i)%root==i) cycle
            entries(i)%next_sibling=entries(j)%first_child
            entries(j)%first_child=i
        end do
        call link_calls(entries)
        ok=.true.
    end subroutine

    subroutine link_calls(entries)
        type(project_unit), intent(inout) :: entries(:)
        logical :: visiting(size(entries)),data
        integer :: i,j,n
        character(:), allocatable :: key
        type(call_ref), allocatable :: edges(:)
        visiting=.false.
        do i=1,size(entries)
            associate(d=>entries(i)%unit)
                if (entries(i)%root==0.or.entries(i)%root==i) then
                    allocate(entries(i)%calls(0),entries(i)%specifics(0))
                    cycle
                end if
                allocate(entries(i)%specifics(d%specifics%n))
                do j=1,d%specifics%n
                    entries(i)%specifics(j)=child(entries,entries(i)%parent,d%specifics%list(j)%value,.true.)
                end do
                allocate(edges(d%candidates%n))
                n=0
                do j=1,d%candidates%n
                    associate(edge=>edges(n+1))
                        edge%label=d%candidates%list(j)%value
                        key=lower(edge%label)
                        edge%target=resolve(entries,visiting,i,key,edge%origin,edge%remote,data,edge%ambiguous)
                        if (data) cycle
                        if (edge%target==0.and..not.edge%ambiguous.and.len(edge%origin)==0.and.intrinsic_name(key)) cycle
                        n=n+1
                    end associate
                end do
                entries(i)%calls=edges(:n)
                deallocate(edges)
            end associate
        end do
    end subroutine

    integer function module_index(entries,name) result(idx)
        type(project_unit), intent(in) :: entries(:)
        character(*), intent(in) :: name
        integer :: i
        idx=0
        do i=2,size(entries)
            if (entries(i)%root/=i) cycle
            if (entries(i)%key/=name) cycle
            idx=i
            return
        end do
    end function

    integer function child(entries,parent,name,specific) result(idx)
        type(project_unit), intent(in) :: entries(:)
        integer, intent(in) :: parent
        character(*), intent(in) :: name
        logical, intent(in) :: specific
        integer :: h,next
        idx=0
        next=entries(parent)%first_child
        do while(next/=0)
            h=next
            next=entries(h)%next_sibling
            if (entries(h)%key/=name) cycle
            select case(entries(h)%unit%kind)
            case ('type')
                cycle
            case ('interface')
                if (specific) cycle
                idx=h
                return
            case default
                idx=h
            end select
        end do
    end function

    logical function published(entries,idx)
        type(project_unit), intent(in) :: entries(:)
        integer, intent(in) :: idx
        integer :: parent
        parent=entries(idx)%parent
        published=.false.
        if (parent==0) return
        published=parent==entries(idx)%root.and.visible(entries(parent)%unit,entries(idx)%key)
    end function

    ! Follow USE edges recursively, keeping a path-local cycle guard so
    ! independent imports of the same target do not become ambiguous.
    recursive integer function resolve(entries,visiting,idx,name,source,symbol,is_data,unclear) result(match)
        type(project_unit), intent(in) :: entries(:)
        logical, intent(inout) :: visiting(:)
        integer, intent(in) :: idx
        character(*), intent(in) :: name
        character(:), allocatable, intent(out) :: source,symbol
        logical, intent(out) :: is_data,unclear
        logical :: imported_data,conflict
        integer :: scope,h,m,b,c,candidate
        character(:), allocatable :: module_name,via,remote_name
        match=0
        source=''
        symbol=''
        is_data=.false.
        unclear=.false.
        scope=idx
        do while(scope>1)
            associate(d=>entries(scope)%unit)
                if (d%args%has(name)) then
                    is_data=.true.
                    return
                end if
                if (d%intrinsics%has(name)) then
                    is_data=.true.
                    return
                end if
                if (d%externals%has(name)) then
                    match=child(entries,1,name,.true.)
                    return
                end if
                if (d%objects%has(name)) then
                    is_data=.true.
                    return
                end if
                match=child(entries,scope,name,.false.)
                if (match/=0) return
                if (entries(scope)%key==name.and.entries(scope)%root/=scope.and. &
                    d%kind/='type'.and.d%kind/='interface') then
                    match=scope
                    return
                end if
                do h=1,d%imports%n+d%uses%n
                    if (h<=d%imports%n) then
                        associate(item=>d%imports%list(h)%value)
                            b=index(item,':')
                            if (item(:b-1)/=name) cycle
                            c=index(item,':',back=.true.)
                            module_name=item(b+1:c-1)
                            symbol=item(c+1:)
                        end associate
                    else
                        module_name=d%uses%list(h-d%imports%n)%value
                        symbol=name
                    end if
                    m=module_index(entries,module_name)
                    if (m==0) then
                        if (h>d%imports%n) cycle
                        source=module_name
                        return
                    end if
                    if (visiting(m).or..not.visible(entries(m)%unit,symbol)) cycle
                    visiting(m)=.true.
                    candidate=resolve(entries,visiting,m,symbol,via,remote_name,imported_data,conflict)
                    visiting(m)=.false.
                    if (imported_data.or.conflict) then
                        is_data=imported_data
                        unclear=conflict
                        match=0
                        return
                    end if
                    if (len(via)>0) then
                        source=via
                        symbol=remote_name
                        return
                    end if
                    if (candidate==0) cycle
                    if (.not.published(entries,candidate)) cycle
                    if (match/=0.and.match/=candidate) then
                        unclear=.true.
                        match=0
                        return
                    end if
                    match=candidate
                end do
                if (match/=0) return
            end associate
            scope=entries(scope)%parent
        end do
        if (entries(idx)%root/=idx) match=child(entries,1,name,.false.)
    end function
end module
