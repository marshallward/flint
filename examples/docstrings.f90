!> Print leading documentation by token or outline entry.
!! This example interprets comments without building a semantic project.
program docstrings
    use flint_source, only: source_file, token, liminal, source_fragment
    use flint_source, only: source_outline, outline_entry
    implicit none
    type(source_file), target :: source
    type(token) :: word
    type(liminal) :: gap
    type(source_outline) :: tree
    type(outline_entry) :: node
    character(:), allocatable :: path,description
    character(16) :: option
    integer :: i,n,arg
    logical :: ok,by_scope

    arg=command_argument_count()
    by_scope=arg==2
    if (by_scope) then
        call get_command_argument(1,option)
        if (option/='--outline') error stop 'Usage: docstrings [--outline] FILE'
    else if (arg/=1) then
        error stop 'Usage: docstrings [--outline] FILE'
    end if
    call get_command_argument(arg,length=n)
    allocate(character(n) :: path)
    call get_command_argument(arg,path)
    call source%load(path,ok)
    if (.not.ok) error stop 'Cannot load source'
    n=source%token_count()
    if (by_scope) then
        call source%outline(tree)
        n=tree%count()
    end if
    do i=1,n
        if (by_scope) then
            node=tree%entry(i)
            if (node%is_implicit()) cycle
            word=node%first_token()
        else
            word=source%token(i)
        end if
        gap=word%before()
        description=docstring(gap)
        if (len(description)==0) cycle
        if (by_scope) then
            print '(i0,3a)',node%line(),': ',trim(trim(node%kind())//' '//node%name()),':'
        else
            print '(i0,3a)',word%line(),': ',word%spelling(),':'
        end if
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
