! Direct compilation prerequisites. Only names and paths survive each file scan.
module build_dependencies
    use iso_fortran_env, only: error_unit
    use bulk_scanner, only: lower
    use preprocessing, only: string, options
    use frontend, only: source_file, analysis_request, analyze_file
    use inclusion, only: all_headers, compose_includes
    use semantic_views, only: semantic_source
    use syntax, only: statement, classify
    use flint_statements, only: stmt_module, stmt_submodule, stmt_use
    use association_syntax, only: use_spec, read_use
    use intrinsic_modules, only: intrinsic_module, nonintrinsic_module
    use project_names, only: names, sort_names
    implicit none
    private
    public :: build_unit, collect_dependencies, coupling_node

    type coupling_node
        character(:), allocatable :: name, path
        type(names) :: dependencies, consumers
        integer :: total_in=0, total_out=0
    end type

    type build_unit
        character(:), allocatable :: path
        type(names) :: provides, imports, headers, prerequisites
        type(names), private :: compiler_modules, parents
        type(coupling_node), allocatable, private :: parts(:)
    end type
contains
    subroutine scan_unit(path,config,unit,ok,by_module)
        character(*), intent(in) :: path
        type(options), intent(in) :: config
        type(build_unit), intent(out) :: unit
        logical, intent(out) :: ok
        logical, intent(in) :: by_module
        type(source_file), target :: source
        type(semantic_source), target :: joined
        type(semantic_source), pointer :: v
        type(statement), allocatable :: items(:)
        type(use_spec) :: spec
        character(:), allocatable :: key,ancestor,parent
        integer :: s,first,last,part,closing

        unit%path=path
        call analyze_file(path,config,analysis_request(semantic=.true.,capture_headers=.true.),source,ok)
        if (.not.ok) return
        call compose_includes(path,source,config,all_headers(),joined,ok,headers=unit%headers)
        if (.not.ok) return
        v=>source%index%view
        if (allocated(joined%stmt)) v=>joined
        call classify(v%text,v%lo,v%hi,v%hash,v%stmt,v%units,items)
        ! Slot zero groups consumers outside modules (e.g. a program).
        ! A USE in a contained procedure belongs to its enclosing module.
        if (by_module) allocate(unit%parts(0:count(items%kind==stmt_module.or.items%kind==stmt_submodule)))
        part=0
        closing=0
        ok=.false.
        do s=1,size(v%stmt)-1
            if (s>closing) part=0
            first=items(s)%code
            last=v%stmt(s+1)
            select case(items(s)%kind)
            case(stmt_use)
                spec=read_use(v,first,last)
                if (spec%module_token==0) then
                    write(error_unit,'(a)') path//': invalid USE statement'
                    return
                end if
                if (spec%preference==intrinsic_module) cycle
                key=word(spec%module_token)
                call add_import(key)
                if (spec%preference/=nonintrinsic_module.and. &
                    (spec%standard.or.key=='omp_lib'.or.key=='omp_lib_kinds')) call unit%compiler_modules%add(key)
                cycle
            case(stmt_module,stmt_submodule)
                if (items(s)%name==0) then
                    write(error_unit,'(a)') path//': invalid module header'
                    return
                end if
                key=word(items(s)%name)
                if (by_module) then
                    part=unit%provides%n+1
                    closing=items(s)%closing
                    if (closing<=s) then
                        write(error_unit,'(a)') path//': incomplete module '//key
                        return
                    end if
                end if
                if (items(s)%kind==stmt_submodule) then
                    ancestor=word(first+2)
                    parent=ancestor
                    if (last==first+6) parent=ancestor//':'//word(first+4)
                    call unit%parents%add(parent)
                    call add_import(parent)
                    key=ancestor//':'//key
                end if
            case default
                cycle
            end select
            if (unit%provides%has(key)) then
                write(error_unit,'(a)') path//': duplicate module '//key
                return
            end if
            call unit%provides%add(key)
            if (by_module) unit%parts(part)%name=key
        end do
        call sort_names(unit%headers)
        call sort_names(unit%provides)
        call sort_names(unit%imports)
        ok=.true.
    contains
        subroutine add_import(name)
            character(*), intent(in) :: name
            call unit%imports%add(name)
            if (by_module) call unit%parts(part)%dependencies%add(name)
        end subroutine

        function word(t) result(value)
            integer, intent(in) :: t
            character(:), allocatable :: value
            value=lower(transfer(v%text(v%lo(t)+1:v%hi(t)),repeat(' ',v%hi(t)-v%lo(t))))
        end function
    end subroutine

    subroutine collect_dependencies(files,config,external_modules,units,ok,coupling,strict)
        type(string), intent(in) :: files(:)
        type(options), intent(in) :: config
        type(names), intent(in) :: external_modules
        type(build_unit), allocatable, intent(out) :: units(:)
        type(coupling_node), allocatable, optional, intent(out) :: coupling(:)
        logical, optional, intent(in) :: strict
        logical, intent(out) :: ok
        type(options) :: settings
        type(names) :: paths,providers,warned
        integer, allocatable :: owner(:),state(:)
        integer :: i,j,k,n
        logical :: valid,allow_missing

        ok=.false.
        allow_missing=present(coupling)
        if (present(strict)) allow_missing=allow_missing.and..not.strict
        settings=config
        settings%keep_empty_headers=.true.
        do i=1,size(files)
            call paths%add(files(i)%value)
        end do
        call sort_names(paths)
        allocate(units(paths%n))
        n=0
        do i=1,paths%n
            call scan_unit(paths%list(i)%value,settings,units(i),valid,present(coupling))
            if (.not.valid) return
            n=n+units(i)%provides%n
        end do
        allocate(owner(n))
        do i=1,paths%n
            do j=1,units(i)%provides%n
                associate(key=>units(i)%provides%list(j)%value)
                    k=providers%locate(key)
                    if (k/=0) then
                        write(error_unit,'(a)') 'duplicate module '//key//': '//units(owner(k))%path//' and '//units(i)%path
                        return
                    end if
                    call providers%add(key,k)
                    owner(k)=i
                end associate
            end do
        end do
        do i=1,paths%n
            do j=1,units(i)%imports%n
                associate(key=>units(i)%imports%list(j)%value)
                    k=providers%locate(key)
                    if (k==0) then
                        if (units(i)%compiler_modules%has(key).or.external_modules%has(key)) cycle
                        if (allow_missing.and..not.units(i)%parents%has(key)) then
                            if (.not.warned%has(key)) then
                                write(error_unit,'(a)') units(i)%path//': warning: unresolved module '//key// &
                                    '; assuming external'
                                call warned%add(key)
                            end if
                            cycle
                        end if
                        write(error_unit,'(a)') units(i)%path//': unresolved module '//key
                        return
                    end if
                    if (owner(k)/=i) call units(i)%prerequisites%add(units(owner(k))%path)
                end associate
            end do
            call sort_names(units(i)%prerequisites)
        end do
        if (present(coupling)) then
            call measure_coupling(units,providers,coupling,ok)
            return
        end if
        allocate(state(paths%n),source=0)
        do i=1,paths%n
            if (.not.visit(i)) return
        end do
        ok=.true.
    contains
        recursive logical function visit(id) result(acyclic)
            integer, intent(in) :: id
            integer :: p,next
            acyclic=.true.
            if (state(id)==2) return
            state(id)=1
            do p=1,units(id)%prerequisites%n
                next=paths%locate(units(id)%prerequisites%list(p)%value)
                acyclic=.false.
                if (state(next)==1) then
                    write(error_unit,'(a)') 'dependency cycle: '//units(id)%path//' -> '//units(next)%path
                    return
                end if
                if (.not.visit(next)) return
                acyclic=.true.
            end do
            state(id)=2
        end function
    end subroutine

    subroutine measure_coupling(units,providers,nodes,ok)
        type(build_unit), intent(in) :: units(:)
        type(names), intent(in) :: providers
        type(coupling_node), allocatable, intent(out) :: nodes(:)
        logical, intent(out) :: ok
        integer, allocatable :: seen(:),queue(:),offset(:),edges(:)
        integer :: i,j,k,n,id,target,head,tail
        ok=.false.
        n=providers%n
        do i=1,size(units)
            if (file_node(units(i))) n=n+1
        end do
        allocate(nodes(n),seen(n),queue(n))
        n=providers%n
        do i=1,size(units)
            do j=0,units(i)%provides%n
                associate(part=>units(i)%parts(j))
                    if (j==0) then
                        if (.not.file_node(units(i))) cycle
                        n=n+1
                        id=n
                        nodes(id)%name='file:'//units(i)%path
                    else
                        id=providers%locate(part%name)
                        nodes(id)%name=part%name
                    end if
                    nodes(id)%path=units(i)%path
                    do k=1,part%dependencies%n
                        associate(key=>part%dependencies%list(k)%value)
                            target=providers%locate(key)
                            if (target==0) cycle
                            call nodes(id)%dependencies%add(key)
                            call nodes(target)%consumers%add(nodes(id)%name)
                        end associate
                    end do
                end associate
            end do
        end do
        ! Resolve names once before walking the graph from each node.
        allocate(offset(n+1),edges(sum(nodes%dependencies%n)))
        offset(1)=0
        do i=1,n
            call sort_names(nodes(i)%dependencies)
            call sort_names(nodes(i)%consumers)
            offset(i+1)=offset(i)+nodes(i)%dependencies%n
            do j=1,nodes(i)%dependencies%n
                edges(offset(i)+j)=providers%locate(nodes(i)%dependencies%list(j)%value)
            end do
        end do
        ! Visit each reachable pair once, even across diamonds. The same
        ! traversal gives both totals without storing a closure matrix.
        seen=0
        do i=1,n
            head=1
            tail=1
            queue(1)=i
            do while(head<=tail)
                id=queue(head)
                head=head+1
                do j=offset(id)+1,offset(id+1)
                    target=edges(j)
                    if (target==i) then
                        write(error_unit,'(a)') 'dependency cycle: '//nodes(id)%name//' -> '//nodes(i)%name
                        return
                    end if
                    if (seen(target)==i) cycle
                    seen(target)=i
                    tail=tail+1
                    queue(tail)=target
                    nodes(target)%total_in=nodes(target)%total_in+1
                end do
            end do
            nodes(i)%total_out=tail-1
        end do
        ok=.true.
    contains
        logical function file_node(unit)
            type(build_unit), intent(in) :: unit
            file_node=unit%provides%n==0.or.unit%parts(0)%dependencies%n>0
        end function
    end subroutine
end module build_dependencies
