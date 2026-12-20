! Cross-file lookup on extracted units. Indices are project-wide; the
! source documents must outlive the index. Slot one groups external units.
module project
    use iso_fortran_env, only: error_unit
    use documentation, only: document, unit_doc, visible
    use paths, only: lower
    implicit none
    private
    public :: project_unit, collect_project, child, published, resolve
    type project_unit
        type(unit_doc), pointer :: unit=>null()
        character(:), allocatable :: key
        ! Root is the containing module, submodule or external group.
        ! Parent follows host association, including across module roots.
        integer :: parent=0,root=0
    end type
contains
    subroutine collect_project(docs,external,entries,ok)
        type(document), target, intent(in) :: docs(:)
        type(unit_doc), target, intent(inout) :: external
        class(project_unit), intent(inout) :: entries(:)
        logical, intent(out) :: ok
        integer :: f,i,j,k,n,base
        ok=.false.
        external%name='External'
        external%kind='external'
        external%summary=''
        external%footer=''
        entries(1)%unit=>external
        entries(1)%key='External'
        n=1
        do f=1,size(docs)
            base=n
            do i=1,ubound(docs(f)%units,1)
                n=n+1
                entries(n)%unit=>docs(f)%units(i)
                associate(e=>entries(n),d=>docs(f)%units(i))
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
        ok=.true.
    end subroutine

    integer function module_index(entries,name) result(idx)
        class(project_unit), intent(in) :: entries(:)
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
        class(project_unit), intent(in) :: entries(:)
        integer, intent(in) :: parent
        character(*), intent(in) :: name
        logical, intent(in) :: specific
        integer :: h
        idx=0
        do h=parent+1,size(entries)
            if (entries(h)%root==h.and.parent/=1) exit
            if (entries(h)%parent/=parent.or.entries(h)%root==0.or.entries(h)%root==h) cycle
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
        class(project_unit), intent(in) :: entries(:)
        integer, intent(in) :: idx
        integer :: parent
        parent=entries(idx)%parent
        published=parent==entries(idx)%root.and.visible(entries(parent)%unit,entries(idx)%key)
    end function

    ! Follow USE edges recursively, keeping a path-local cycle guard so
    ! independent imports of the same target do not become ambiguous.
    recursive integer function resolve(entries,visiting,idx,name,source,symbol,is_data,unclear) result(match)
        class(project_unit), intent(in) :: entries(:)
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
                do h=1,d%count
                    if (lower(d%vars(h)%name)==name) then
                        is_data=.true.
                        return
                    end if
                end do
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
                        if (h<=d%imports%n) source=module_name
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
