module paths
    use iso_fortran_env, only: error_unit
    use project_names, only: names
    use termination, only: exit_status
    use iso_c_binding
    use preprocessing, only: string, options
    use bulk_scanner, only: lower, fixed_form
    use inclusion, only: include_policy
    implicit none
    private
    public :: source_directories, files, nfiles, collect, lower, canonical
    public :: add_dependencies
    public :: exclusions, filter, open_output, source_file, doc_discovery
    logical :: doc_discovery=.false.
    type exclusion
        character(:), allocatable :: label,root
    end type
    type exclusions
        type(exclusion), allocatable :: paths(:)
    contains
        procedure :: add
        procedure :: matches
        procedure :: covers
    end type
    type, public, extends(include_policy) :: selection
        type(exclusions) :: roots,omit
    contains
        procedure :: owned
    end type
    type(string), allocatable :: files(:)
    integer :: nfiles = 0

    interface
        integer(c_int) function ensure_directory(path) bind(c)
            import c_int,c_char
            character(c_char), intent(in) :: path(*)
        end function
        integer(c_int) function canonical_path(path,result,capacity,missing) bind(c)
            import c_int,c_char,c_size_t
            character(c_char), intent(in) :: path(*)
            character(c_char), intent(out) :: result(*)
            integer(c_size_t), value :: capacity
            integer(c_int), value :: missing
        end function
        integer(c_int) function walk_path(root,docs) bind(c)
            import c_int, c_char
            character(c_char), intent(in) :: root(*)
            integer(c_int), value :: docs
        end function
    end interface
contains
    logical function owned(self,name)
        class(selection), intent(in) :: self
        character(*), intent(in) :: name
        character(:), allocatable :: full
        full=canonical(name)
        owned=self%roots%covers(full).and..not.self%omit%covers(full)
    end function

    subroutine open_output(dir,name,unit)
        character(*), intent(in) :: dir,name
        integer, intent(out) :: unit
        integer :: status
        status=ensure_directory(dir//c_null_char)
        if (status==0) open(newunit=unit,file=dir//'/'//name,status='replace',action='write',iostat=status)
        if (status/=0) then
            write(error_unit,'(a)') 'Cannot write '//dir//'/'//name
            call exit_status(2)
        end if
    end subroutine

    subroutine add(self,path)
        class(exclusions), intent(inout) :: self
        character(*), intent(in) :: path
        character(:), allocatable :: full
        full=canonical(path,.true.)
        if (.not.allocated(self%paths)) allocate(self%paths(0))
        if (len(full)>0) self%paths=[self%paths,exclusion(path,full)]
    end subroutine

    logical function matches(self,path)
        class(exclusions), intent(in) :: self
        character(*), intent(in) :: path
        character(:), allocatable :: full
        integer :: j
        matches=.false.
        if (.not.allocated(self%paths)) return
        full=canonical(path)
        do j=1,size(self%paths)
            matches=full==self%paths(j)%root
            if (matches) return
        end do
    end function

    subroutine filter(omit,log)
        type(exclusions), intent(in) :: omit
        integer, optional, intent(in) :: log
        character(:), allocatable :: path
        integer :: i,j,k
        if (.not.allocated(omit%paths)) return
        k=0
        sources: do i=1,nfiles
            path=canonical(files(i)%value,.true.)
            do j=1,size(omit%paths)
                associate(prefix=>omit%paths(j)%root)
                    if (prefix/='/'.and.index(path//'/',prefix//'/')/=1) cycle
                    if (present(log).and.source_file(files(i)%value)) &
                        write(log,'(a)') omit%paths(j)%label//': '//files(i)%value//' -> '//path
                    cycle sources
                end associate
            end do
            k=k+1
            if (i/=k) call move_alloc(files(i)%value,files(k)%value)
        end do sources
        nfiles=k
    end subroutine

    function canonical(path,missing) result(full)
        character(*), intent(in) :: path
        logical, optional, intent(in) :: missing
        character(:), allocatable :: full
        character(4096) :: buffer
        integer :: n,weak
        weak=0
        if (present(missing)) weak=merge(1,0,missing)
        n=canonical_path(path//c_null_char,buffer,len(buffer,kind=c_size_t),weak)
        full=buffer(:max(0,n))
    end function

    logical function covers(self,full)
        class(exclusions), intent(in) :: self
        character(*), intent(in) :: full
        integer :: j
        covers=.false.
        if (.not.allocated(self%paths).or.len(full)==0) return
        do j=1,size(self%paths)
            associate(prefix=>self%paths(j)%root)
                covers=prefix=='/'.or.index(full//'/',prefix//'/')==1
                if (covers) return
            end associate
        end do
    end function

    subroutine collect(root, failed,roots,directory)
        character(*), intent(in) :: root
        logical, intent(inout) :: failed
        type(exclusions), optional, intent(inout) :: roots
        logical, optional, intent(out) :: directory
        integer :: before,pos
        character(:), allocatable :: dir
        before=nfiles
        if (present(directory)) directory=.false.
        if (walk_path(root//c_null_char,merge(1,0,doc_discovery)) /= 0) failed = .true.
        if (.not.present(roots).or.failed) return
        dir=canonical(root)
        if (present(directory)) directory=.true.
        if (nfiles==before+1) then
            if (canonical(files(nfiles)%value)==dir) then
                if (present(directory)) directory=.false.
                pos=index(dir,'/',back=.true.)
                dir=dir(:max(1,pos-1))
            end if
        end if
        if (len(dir)>0.and..not.roots%covers(dir)) call roots%add(dir)
    end subroutine

    ! Place report targets first and link-only sources last. A dependency
    ! overrides directory discovery, but never an explicitly named file.
    ! Canonical keys are for identity only; retain paths as supplied.
    subroutine add_dependencies(dependencies,explicit,roots,omit,inputs,failed)
        type(names), intent(in) :: dependencies,explicit
        type(exclusions), intent(inout) :: roots
        type(exclusions), intent(in) :: omit
        integer, intent(out) :: inputs
        logical, intent(inout) :: failed
        type(names) :: providers,seen,requested
        integer :: i,j,before,primary,targets
        character(:), allocatable :: key
        inputs=nfiles
        if (dependencies%n==0.or.failed) return
        primary=nfiles
        do i=1,explicit%n
            call requested%add(canonical(explicit%list(i)%value))
        end do
        do i=1,dependencies%n
            before=nfiles
            associate(path=>dependencies%list(i)%value)
                call collect(path,failed,roots)
                if (failed) return
                if (nfiles==before) then
                    write(error_unit,'(a)') 'flint: no Fortran sources in dependency: '//path
                    failed=.true.
                    return
                end if
                do j=before+1,nfiles
                    key=canonical(files(j)%value)
                    if (omit%covers(key)) cycle
                    if (.not.source_file(files(j)%value)) then
                        write(error_unit,'(a)') 'flint: expected Fortran source dependency: '//path
                        failed=.true.
                        return
                    end if
                    call providers%add(key)
                end do
            end associate
        end do
        j=0
        targets=0
        do i=1,nfiles
            key=canonical(files(i)%value)
            if (i<=primary) then
                if (providers%has(key).and..not.requested%has(key)) cycle
            else
                if (.not.providers%has(key)) cycle
            end if
            if (seen%has(key)) cycle
            call seen%add(key)
            j=j+1
            if (i<=primary) targets=j
            if (i/=j) call move_alloc(files(i)%value,files(j)%value)
        end do
        inputs=j
        nfiles=targets
        if (targets==0) then
            write(error_unit,'(a)') 'flint: no project sources selected outside dependencies'
            failed=.true.
        end if
    end subroutine

    logical function source_file(path)
        character(*), intent(in) :: path
        select case(lower(path(index(path,'.',back=.true.)+1:)))
        case ('f90','f95','f03','f08','f18','f23')
            source_file=.true.
        case default
            source_file=fixed_form(path)
        end select
    end function

    ! Called serially before the OpenMP file loop.
    subroutine accept_path(bytes, length, explicit_file) bind(c)
        integer(c_size_t), value :: length
        character(c_char), intent(in) :: bytes(length)
        integer(c_int), value :: explicit_file
        character(length) :: path
        type(string), allocatable :: larger(:)
        integer :: i

        path = transfer(bytes,path)
        if (explicit_file==0.and..not.doc_discovery.and..not.source_file(path)) return
        if (explicit_file==2.and..not.source_file(path)) return
        if (.not. allocated(files)) allocate(files(64))
        if (nfiles == size(files)) then
            allocate(larger(2*nfiles))
            do i = 1, nfiles
                call move_alloc(files(i)%value, larger(i)%value)
            end do
            call move_alloc(larger, files)
        end if
        nfiles = nfiles+1
        files(nfiles)%value = path
    end subroutine


    ! Match documentation projects' include search order: explicit -I paths
    ! first, then selected directories (including header-only directories
    ! for gendoc). Only free-form sources enter the parallel parser.
    subroutine source_directories(config,generating)
        type(options), intent(inout) :: config
        logical, intent(in) :: generating
        type(string), allocatable :: dirs(:)
        character(:), allocatable :: dir
        integer :: j,h,pos,kept
        allocate(dirs(config%ndirs+nfiles))
        dirs(:config%ndirs)=config%dirs(:config%ndirs)
        sources: do j=1,nfiles
            pos=index(files(j)%value,'/',back=.true.)
            dir='.'
            if (pos>0) dir=files(j)%value(:max(1,pos-1))
            do h=1,config%ndirs
                if (dirs(h)%value==dir) cycle sources
            end do
            config%ndirs=config%ndirs+1
            dirs(config%ndirs)%value=dir
        end do sources
        call move_alloc(dirs,config%dirs)
        if (.not.generating) return
        kept=0
        do j=1,nfiles
            if (.not.source_file(files(j)%value)) cycle
            kept=kept+1
            if (kept/=j) call move_alloc(files(j)%value,files(kept)%value)
        end do
        nfiles=kept
    end subroutine

end module
