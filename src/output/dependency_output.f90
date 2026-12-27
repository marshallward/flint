module dependency_output
    use iso_fortran_env, only: error_unit, output_unit
    use build_dependencies, only: build_unit, coupling_node
    use project_names, only: names, sort_names
    use json_output, only: quoted
    implicit none
    private
    public :: report_dependencies, report_coupling
contains
    subroutine report_coupling(nodes,json)
        type(coupling_node), intent(in) :: nodes(:)
        logical, intent(in) :: json
        integer :: i,j,k
        integer, allocatable :: order(:)
        allocate(order(size(nodes)))
        do i=1,size(nodes)
            j=i
            do while(j>1)
                k=order(j-1)
                if (nodes(k)%consumers%n>nodes(i)%consumers%n) exit
                if (nodes(k)%consumers%n==nodes(i)%consumers%n.and.nodes(k)%name<nodes(i)%name) exit
                order(j)=k
                j=j-1
            end do
            order(j)=i
        end do
        if (json) then
            print '(a)', '['
        else
            print '(a)', '  Fan-in Fan-out  Total-in Total-out  Module or file'
        end if
        do i=1,size(nodes)
            associate(node=>nodes(order(i)))
                if (json) then
                    call put('  {"name":'//quoted(node%name)//',"path":'//quoted(node%path))
                    write(output_unit,'(4(a,i0))',advance='no') ',"fan_in":',node%consumers%n, &
                        ',"fan_out":',node%dependencies%n,',"total_in":',node%total_in,',"total_out":',node%total_out
                    call json_list('consumers',node%consumers)
                    call json_list('dependencies',node%dependencies)
                    print '(a)', trim(merge('},','} ',i<size(nodes)))
                else
                    print '(2i8,2i10,2x,a)',node%consumers%n,node%dependencies%n,node%total_in,node%total_out,node%name
                end if
            end associate
        end do
        if (json) print '(a)', ']'
    end subroutine

    subroutine report_dependencies(units,mode,build_dir,ok)
        type(build_unit), intent(in) :: units(:)
        character(*), intent(in) :: mode,build_dir
        logical, intent(out) :: ok
        integer :: i,j

        if (mode=='make') then
            call make_rules(units,build_dir,ok)
            return
        end if
        ok=.true.
        if (mode=='dot') print '(a)', 'digraph dependencies {','  rankdir=LR;','  node [shape=box];'
        if (mode=='json') print '(a)', '['
        do i=1,size(units)
            associate(u=>units(i))
                select case(mode)
                case('json')
                    call put('  {"path":'//quoted(u%path))
                    call json_list('provides',u%provides)
                    call json_list('imports',u%imports)
                    call json_list('dependencies',u%prerequisites)
                    call json_list('includes',u%headers)
                    print '(a)', trim(merge('},','} ',i<size(units)))
                case('dot')
                    print '(a)', '  '//quoted(u%path)//';'
                    do j=1,u%prerequisites%n
                        print '(a)', '  '//quoted(u%path)//' -> '//quoted(u%prerequisites%list(j)%value)//';'
                    end do
                    do j=1,u%headers%n
                        print '(a)', '  '//quoted(u%path)//' -> '//quoted(u%headers%list(j)%value)//' [style=dashed];'
                    end do
                case default
                    call put(u%path//':')
                    do j=1,u%prerequisites%n
                        call put(' '//u%prerequisites%list(j)%value)
                    end do
                    do j=1,u%headers%n
                        call put(' '//u%headers%list(j)%value)
                    end do
                    write(output_unit,'()')
                end select
            end associate
        end do
        if (mode=='dot') print '(a)', '}'
        if (mode=='json') print '(a)', ']'
    end subroutine

    subroutine put(text)
        character(*), intent(in) :: text
        write(output_unit,'(a)',advance='no') text
    end subroutine

    subroutine json_list(key,items)
        character(*), intent(in) :: key
        type(names), intent(in) :: items
        integer :: i
        call put(',"'//key//'":[')
        do i=1,items%n
            if (i>1) call put(',')
            call put(quoted(items%list(i)%value))
        end do
        call put(']')
    end subroutine

    function object(path) result(name)
        character(*), intent(in) :: path
        character(:), allocatable :: name
        integer :: start,dot
        start=index(path,'/',back=.true.)+1
        dot=index(path,'.',back=.true.)
        if (dot<=start) dot=len(path)+1
        name=path(start:dot-1)//'.o'
    end function

    subroutine make_rules(units,build_dir,ok)
        type(build_unit), intent(in) :: units(:)
        character(*), intent(in) :: build_dir
        logical, intent(out) :: ok
        character(*), parameter :: safe='abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_./+-'
        type(names) :: targets
        type(names), allocatable :: headers(:),objects(:)
        character(:), allocatable :: name,line,prefix
        integer, allocatable :: owner(:)
        integer :: i,j,k

        ! Validate all paths before emitting any make syntax. Never interpret
        ! metacharacters from source filenames as Make expressions.
        ok=.false.
        prefix=''
        if (len(build_dir)>0) prefix='$(OUT)/'
        allocate(headers(size(units)),objects(size(units)),owner(size(units)))
        do i=1,size(units)
            name=object(units(i)%path)
            if (verify(name,safe)/=0) then
                write(error_unit,'(a)') 'unsupported Make target: '//name
                return
            end if
            if (targets%has(name)) then
                write(error_unit,'(a)') 'duplicate object name: '//name
                return
            end if
            call targets%add(name)
            do j=1,units(i)%headers%n
                name=units(i)%headers%list(j)%value
                if (verify(name,safe)/=0) then
                    write(error_unit,'(a)') 'unsupported Make prerequisite: '//name
                    return
                end if
                if (len(build_dir)>0.and.index(name,build_dir//'/')==1) name=prefix//name(len(build_dir)+2:)
                call headers(i)%add(name)
            end do
            do j=1,units(i)%prerequisites%n
                call objects(i)%add(prefix//object(units(i)%prerequisites%list(j)%value))
            end do
            call sort_names(headers(i))
            call sort_names(objects(i))
        end do
        call sort_names(targets)
        do i=1,size(units)
            owner(targets%locate(object(units(i)%path)))=i
        end do
        print '(a)', '# Generated by flint dependencies --make. Do not edit.', &
            '# Each object is built together with its module files.', ''
        do k=1,targets%n
            i=owner(k)
            if (headers(i)%n+objects(i)%n==0) cycle
            line=prefix//targets%list(k)%value//':'
            call append(headers(i))
            call append(objects(i))
            print '(a)', line
        end do
        ok=.true.
    contains
        subroutine append(items)
            type(names), intent(in) :: items
            integer :: p
            do p=1,items%n
                associate(dep=>items%list(p)%value)
                    if (len(line)+len(dep)>99) then
                        print '(a)', line//' '//achar(92)
                        line='   '
                    end if
                    line=line//' '//dep
                end associate
            end do
        end subroutine
    end subroutine
end module dependency_output
