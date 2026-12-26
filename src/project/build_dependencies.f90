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
    public :: build_unit, collect_dependencies

    type build_unit
        character(:), allocatable :: path
        type(names) :: provides, imports, headers, prerequisites
        type(names), private :: compiler_modules
    end type
contains
    subroutine scan_unit(path,config,unit,ok)
        character(*), intent(in) :: path
        type(options), intent(in) :: config
        type(build_unit), intent(out) :: unit
        logical, intent(out) :: ok
        type(source_file), target :: source
        type(semantic_source), target :: joined
        type(semantic_source), pointer :: v
        type(statement), allocatable :: items(:)
        type(use_spec) :: spec
        character(:), allocatable :: key,ancestor
        integer :: s,first,last

        unit%path=path
        call analyze_file(path,config,analysis_request(semantic=.true.,capture_headers=.true.),source,ok)
        if (.not.ok) return
        call compose_includes(path,source,config,all_headers(),joined,ok,headers=unit%headers)
        if (.not.ok) return
        v=>source%index%view
        if (allocated(joined%stmt)) v=>joined
        call classify(v%text,v%lo,v%hi,v%hash,v%stmt,v%units,items)
        ok=.false.
        do s=1,size(v%stmt)-1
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
                call unit%imports%add(key)
                if (spec%preference/=nonintrinsic_module.and. &
                    (spec%standard.or.key=='omp_lib'.or.key=='omp_lib_kinds')) call unit%compiler_modules%add(key)
                cycle
            case(stmt_module,stmt_submodule)
                if (items(s)%name==0) then
                    write(error_unit,'(a)') path//': invalid module header'
                    return
                end if
                key=word(items(s)%name)
                if (items(s)%kind==stmt_submodule) then
                    ancestor=word(first+2)
                    if (last==first+6) then
                        call unit%imports%add(ancestor//':'//word(first+4))
                    else
                        call unit%imports%add(ancestor)
                    end if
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
        end do
        call sort_names(unit%headers)
        call sort_names(unit%provides)
        call sort_names(unit%imports)
        ok=.true.
    contains
        function word(t) result(value)
            integer, intent(in) :: t
            character(:), allocatable :: value
            value=lower(transfer(v%text(v%lo(t)+1:v%hi(t)),repeat(' ',v%hi(t)-v%lo(t))))
        end function
    end subroutine

    subroutine collect_dependencies(files,config,external_modules,units,ok)
        type(string), intent(in) :: files(:)
        type(options), intent(in) :: config
        type(names), intent(in) :: external_modules
        type(build_unit), allocatable, intent(out) :: units(:)
        logical, intent(out) :: ok
        type(options) :: settings
        type(names) :: paths,providers
        integer, allocatable :: owner(:),state(:)
        integer :: i,j,k,n
        logical :: valid

        ok=.false.
        settings=config
        settings%keep_empty_headers=.true.
        do i=1,size(files)
            call paths%add(files(i)%value)
        end do
        call sort_names(paths)
        allocate(units(paths%n))
        n=0
        do i=1,paths%n
            call scan_unit(paths%list(i)%value,settings,units(i),valid)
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
                        write(error_unit,'(a)') units(i)%path//': unresolved module '//key
                        return
                    end if
                    if (owner(k)/=i) call units(i)%prerequisites%add(units(owner(k))%path)
                end associate
            end do
            call sort_names(units(i)%prerequisites)
        end do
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
end module build_dependencies
