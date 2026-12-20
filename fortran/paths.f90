module paths
    use iso_c_binding
    use preprocessing, only: string
    implicit none
    private
    public :: files, nfiles, collect, lower, canonical
    type(string), allocatable :: files(:)
    integer :: nfiles = 0

    interface
        integer(c_int) function canonical_path(path,result,capacity) bind(c)
            import c_int,c_char,c_size_t
            character(c_char), intent(in) :: path(*)
            character(c_char), intent(out) :: result(*)
            integer(c_size_t), value :: capacity
        end function
        integer(c_int) function walk_path(root) bind(c)
            import c_int, c_char
            character(c_char), intent(in) :: root(*)
        end function
    end interface
contains
    function canonical(path) result(full)
        character(*), intent(in) :: path
        character(:), allocatable :: full
        character(4096) :: buffer
        integer :: n
        n=canonical_path(path//c_null_char,buffer,len(buffer,kind=c_size_t))
        full=buffer(:max(0,n))
    end function

    subroutine collect(root, failed)
        character(*), intent(in) :: root
        logical, intent(inout) :: failed
        if (walk_path(root//c_null_char) /= 0) failed = .true.
    end subroutine

    ! Called serially before the OpenMP file loop.
    subroutine accept_path(bytes, length, explicit_file) bind(c)
        integer(c_size_t), value :: length
        character(c_char), intent(in) :: bytes(length)
        integer(c_int), value :: explicit_file
        character(length) :: path
        type(string), allocatable :: larger(:)
        integer :: i

        path = transfer(bytes,path)
        if (explicit_file == 0) then
            select case (lower(path(index(path,'.',back=.true.)+1:)))
            case ('f90','f95','f03','f08','f18','f23')
                ! Free-form Fortran source.
            case default
                return
            end select
        end if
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

    pure function lower(value) result(folded)
        character(*), intent(in) :: value
        character(len(value)) :: folded
        integer :: j
        folded = value
        do j = 1, len(value)
            select case (value(j:j))
            case ('A':'Z')
                folded(j:j) = achar(iachar(value(j:j))+32)
            end select
        end do
    end function
end module
