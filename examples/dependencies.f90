! Print one row per direct input of an assignment in a single file.
program dependencies
    use flint_analysis, only: analysis_file, options
    use flint_semantics, only: semantic_index, region_list, statement_access, dependency_cursor, dependency_kind
    implicit none
    type(analysis_file), target :: file
    type(semantic_index), target :: idx
    type(region_list) :: regions
    type(statement_access) :: uses
    type(dependency_cursor) :: cursor
    character(:), allocatable :: path,lhs
    integer :: n,s,i
    logical :: ok

    if (command_argument_count()/=1) error stop 'Usage: dependencies FILE'
    call get_command_argument(1,length=n)
    allocate(character(n) :: path)
    call get_command_argument(1,path)
    call file%load(path,ok,options(enabled=.true.))
    if (.not.ok) error stop 'Cannot load source'
    call idx%build(file)
    do s = 1, idx%statement_count()
        call idx%regions(s,regions,access=.true.)
        call idx%dependencies(s,regions,uses,cursor)
        if (uses%destination==0) cycle
        lhs=idx%spelling(uses%items(uses%destination)%token)
        do i=1,uses%count
            if (i==uses%destination) cycle
            associate(input=>uses%items(i))
                print '(i0,6a)',s,': ',lhs,' <- ',trim(dependency_kind(input)),':',idx%spelling(input%token)
            end associate
        end do
    end do
end program
