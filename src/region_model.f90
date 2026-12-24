! Reusable expression and coshape storage. All spans belong to one semantic view.
module region_model
    use semantic_views, only: semantic_source
    use control_syntax, only: implied_do_spec
    use declarations, only: span
    use array_specs, only: array_spec, read_array_spec
    use coarray_syntax, only: coshape_spec, read_coshape
    use flint_roles, only: role_lower_bound, role_lower_cobound, role_none, role_upper_bound, role_upper_cobound
    implicit none
    private
    public :: expression_region, region_list
    integer, parameter, public :: coverage_complete=1, coverage_partial=2, coverage_unsupported=3
    character(11), parameter, public :: coverage_label(*) = [character(11) :: 'complete','partial','unsupported']

    type expression_region
        type(span) :: tokens
        integer :: role = role_none
        integer :: associate_name=0
        integer :: implied_index=0, data_set=0
    end type
    public :: implied_do_spec
    type region_list
        type(expression_region), allocatable :: items(:)
        type(coshape_spec), allocatable :: coshapes(:)
        integer :: ncoshapes=0
        type(implied_do_spec), allocatable :: loops(:)
        integer :: nloops=0
        integer :: image_control=0, all_images=0
        integer :: count=0
        integer :: coverage=coverage_complete
    contains
        procedure :: reset
        procedure :: complete
        procedure :: finish
        procedure :: append_loop
        procedure :: add
        procedure :: incomplete
        procedure :: bounds
        procedure :: cobounds
    end type
contains
    subroutine reset(result)
        class(region_list), intent(inout) :: result
        ! Keep capacity, including the nested buffers in prior coshape records.
        result%count = 0
        result%ncoshapes = 0
        result%nloops = 0
        result%image_control = 0
        result%all_images = 0
        result%coverage = coverage_complete
    end subroutine

    pure logical function complete(result)
        class(region_list), intent(in) :: result
        complete = result%coverage == coverage_complete
    end function

    subroutine finish(result)
        class(region_list), intent(inout) :: result
        if (result%count == 0 .and. .not.result%complete()) result%coverage = coverage_unsupported
    end subroutine

    subroutine append_loop(result,loop)
        class(region_list), intent(inout) :: result
        type(implied_do_spec), intent(in) :: loop
        type(implied_do_spec), allocatable :: more(:)
        if (.not.allocated(result%loops)) allocate(result%loops(4))
        if (result%nloops == size(result%loops)) then
            allocate(more(2*result%nloops))
            more(:result%nloops) = result%loops
            call move_alloc(more,result%loops)
        end if
        result%nloops = result%nloops+1
        result%loops(result%nloops) = loop
    end subroutine

    subroutine incomplete(result)
        class(region_list), intent(inout) :: result
        result%coverage = coverage_partial
    end subroutine

    subroutine add(result,a,b,role,index_token,set_number)
        class(region_list), intent(inout) :: result
        integer, optional, intent(in) :: index_token,set_number
        integer, intent(in) :: a,b
        integer, intent(in) :: role
        type(expression_region), allocatable :: more(:)
        if (a>b) then
            call result%incomplete()
            return
        end if
        if (.not.allocated(result%items)) allocate(result%items(4))
        if (result%count==size(result%items)) then
            allocate(more(2*result%count))
            more(:result%count)=result%items
            call move_alloc(more,result%items)
        end if
        result%count=result%count+1
        associate (entry => result%items(result%count))
            entry = expression_region(span(a,b),role)
            if (present(index_token)) entry%implied_index = index_token
            if (present(set_number)) entry%data_set = set_number
        end associate
    end subroutine

    subroutine bounds(result, view, first, last, allocation)
        class(region_list), intent(inout) :: result
        type(semantic_source), intent(in) :: view
        integer, intent(in) :: first, last
        logical, optional, intent(in) :: allocation
        type(array_spec) :: spec
        integer :: i

        call read_array_spec(view, span(first, last), spec, allocation=allocation)
        if (.not. spec%complete) then
            call result%incomplete()
            return
        end if
        do i = 1, size(spec%dims)
            associate (d => spec%dims(i))
                if (d%lower%first /= 0) call result%add(d%lower%first, d%lower%last, role_lower_bound)
                if (d%upper%first /= 0) call result%add(d%upper%first, d%upper%last, role_upper_bound)
            end associate
        end do
    end subroutine bounds

    subroutine cobounds(result, view, a, b, allocation_statement)
        class(region_list), intent(inout) :: result
        type(semantic_source), intent(in) :: view
        integer, intent(in) :: a,b
        integer, optional, intent(in) :: allocation_statement
        type(coshape_spec), allocatable :: more(:)
        integer :: i,n
        if (.not.allocated(result%coshapes)) allocate(result%coshapes(2))
        n=result%ncoshapes
        if (n==size(result%coshapes)) then
            allocate(more(2*n))
            more(:n)=result%coshapes
            call move_alloc(more,result%coshapes)
        end if
        result%ncoshapes=n+1
        associate(c=>result%coshapes(n+1))
            call read_coshape(view,span(a,b),c,present(allocation_statement))
            if (.not.c%complete) then
                call result%incomplete()
                return
            end if
            if (present(allocation_statement)) result%image_control = allocation_statement
            do i=1,c%corank
                associate(l=>c%bounds(i)%lower,u=>c%bounds(i)%upper)
                    if (l%first/=0) call result%add(l%first,l%last,role_lower_cobound)
                    if (u%first/=0) call result%add(u%first,u%last,role_upper_cobound)
                end associate
            end do
        end associate
    end subroutine
end module region_model
