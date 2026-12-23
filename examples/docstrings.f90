!> Print leading documentation and the token immediately following it.
!! This example interprets comments without building a semantic project.
program docstrings
    use flint_source, only: source_file, token, liminal, source_fragment
    implicit none
    type(source_file), target :: source
    type(token) :: word
    type(liminal) :: gap
    character(:), allocatable :: path,description
    integer :: i,n
    logical :: ok

    if (command_argument_count()/=1) error stop 'Usage: docstrings FILE'
    call get_command_argument(1,length=n)
    allocate(character(n) :: path)
    call get_command_argument(1,path)
    call source%load(path,ok)
    if (.not.ok) error stop 'Cannot load source'
    do i=1,source%token_count()
        word=source%token(i)
        gap=word%before()
        description=docstring(gap)
        if (len(description)==0) cycle
        print '(i0,3a)',word%line(),': ',word%spelling(),':'
        print '(a)',description
    end do
contains
    !> Read a contiguous !> block with optional !! continuation lines.
    function docstring(gap) result(value)
        type(liminal), intent(in) :: gap
        character(:), allocatable :: value,raw
        type(source_fragment) :: part
        integer :: j
        logical :: ended

        value=''
        ended=.false.
        do j=1,gap%count()
            part=gap%fragment(j)
            select case(part%kind())
            case('whitespace')
                cycle
            case('newline')
                if (ended) value=''
                ended=.true.
            case('comment')
                raw=part%text()
                if (index(raw,'!>')==1) then
                    value=adjustl(raw(3:))
                else if (index(raw,'!!')==1.and.len(value)>0) then
                    value=trim(value)//new_line('a')//adjustl(raw(3:))
                else
                    value=''
                end if
                ended=.false.
            case default
                value=''
            end select
        end do
        value=trim(value)
    end function
end program
