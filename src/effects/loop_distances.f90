! Match element offsets against the integer progressions of a DO header.
module loop_distances
    use semantic_views, only: semantic_source
    use declarations, only: span
    use syntax, only: statement
    use flint_statements, only: stmt_do
    use control_syntax, only: loop_control, read_loop
    use concurrent_syntax, only: concurrent_header, concurrent_control, read_concurrent
    use token_syntax, only: next_field
    use array_specs, only: literal_bound
    use array_characteristics, only: trip_count
    implicit none
    private
    public :: distance_info, distance_axis, read_axes, constrain, solve_distances
    integer, parameter, public :: distance_unknown=0, distance_disjoint=1, distance_candidate=2

    type distance_axis
        integer :: opening=0, index_token=0, step=0, trips=-1
        logical :: concurrent=.false.
        logical :: literal_start=.false., constrained=.false.
        integer :: index_delta=0
        integer :: distance=0
        logical :: known=.false.
        integer :: start_token=0
        logical :: invariant_start=.false.
    end type
    type distance_info
        integer :: status=distance_unknown
        logical :: concurrent=.false.
        type(distance_axis), allocatable :: axes(:)
        logical :: partial=.false.
    end type
contains
    ! Keep axes in outer-to-inner order, and concurrent controls in
    ! header order. Reject a requested outer loop outside this nest.
    subroutine read_axes(v,items,opening,outermost,info)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        integer, intent(in) :: opening,outermost
        type(distance_info), intent(out) :: info
        type(distance_info) :: header
        integer :: p,parent
        if (outermost<1.or.outermost>opening) return
        p=opening
        do
            if (items(p)%kind==stmt_do) then
                call read_header(v,items(p),p,header)
                if (.not.allocated(header%axes)) exit
                header%axes%opening=p
                header%axes%concurrent=header%concurrent
                if (allocated(info%axes)) then
                    info%axes=[header%axes,info%axes]
                else
                    call move_alloc(header%axes,info%axes)
                end if
                info%concurrent=info%concurrent.or.header%concurrent
                if (p==outermost) return
            end if
            parent=items(p)%parent
            if (parent<outermost.or.parent>=p) exit
            p=parent
        end do
        info=distance_info()
    end subroutine

    subroutine read_header(v,item,opening,info)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: item
        integer, intent(in) :: opening
        type(distance_info), intent(out) :: info
        type(loop_control) :: loop
        type(concurrent_header) :: header
        type(concurrent_control) :: control
        integer :: cursor,j

        loop=read_loop(v,item%code,v%stmt(opening+1))
        if (.not.loop%complete.or.loop%label/=0) return
        if (loop%variable/=0) then
            control%name=loop%variable
            cursor=loop%limits%first
            if (.not.next_field(v,cursor,loop%limits%last,control%lower)) return
            if (.not.next_field(v,cursor,loop%limits%last,control%upper)) return
            if (cursor/=0) then
                if (.not.next_field(v,cursor,loop%limits%last,control%step)) return
                if (cursor/=0) return
            end if
            allocate(info%axes(1))
            call progression(control,info%axes(1))
        else if (loop%concurrent/=0) then
            call read_concurrent(v,opening,item,header)
            if (.not.header%complete) return
            info%concurrent=.true.
            allocate(info%axes(size(header%controls)))
            do j=1,size(header%controls)
                call progression(header%controls(j),info%axes(j))
            end do
        end if
    contains
        subroutine progression(c,axis)
            type(concurrent_control), intent(in) :: c
            type(distance_axis), intent(out) :: axis
            integer :: lower,upper,step
            axis%index_token=c%name
            step=1
            if (c%step%first/=0) then
                if (.not.literal_bound(v,c%step,step)) return
            end if
            axis%step=step
            if (.not.literal_bound(v,c%lower,lower)) then
                ! A reaching read at this token can establish a stable
                ! start for a name or a name plus a signed literal.
                associate(lo=>c%lower)
                    if (lo%first==lo%last) axis%start_token=lo%first
                    if (lo%last==lo%first+2) then
                        if (literal_bound(v,span(lo%first+1,lo%last),lower)) axis%start_token=lo%first
                    end if
                end associate
                return
            end if
            axis%literal_start=.true.
            if (.not.literal_bound(v,c%upper,upper)) return
            axis%trips=trip_count(lower,upper,step)
        end subroutine
    end subroutine

    ! For the two elements to match, right_index - left_index must
    ! equal left_offset - right_offset in every matching dimension.
    subroutine constrain(info,token,delta)
        type(distance_info), intent(inout) :: info
        integer, intent(in) :: token,delta
        integer :: k
        do k=1,size(info%axes)
            associate(axis=>info%axes(k))
                if (axis%index_token/=token) cycle
                if (axis%constrained.and.axis%index_delta/=delta) info%status=distance_disjoint
                axis%index_delta=delta
                axis%constrained=.true.
                return
            end associate
        end do
    end subroutine

    ! Convert index changes to signed iteration counts, outermost first.
    ! A symbolic inner start can change when an outer iteration changes.
    ! Controls in one concurrent header share a single evaluation of bounds.
    subroutine solve_distances(info)
        type(distance_info), intent(inout) :: info
        integer :: k,opening,d
        logical :: same_outer,same_header
        if (.not.allocated(info%axes).or.info%status==distance_disjoint) return
        if (any(info%axes%step==0)) return
        opening=0
        same_outer=.true.
        same_header=.true.
        do k=1,size(info%axes)
            associate(axis=>info%axes(k))
                if (axis%opening/=opening) then
                    same_outer=same_outer.and.same_header
                    same_header=.true.
                    opening=axis%opening
                end if
                if (.not.axis%constrained.or.(.not.same_outer.and..not.axis%literal_start.and..not.axis%invariant_start)) then
                    same_header=.false.
                    cycle
                end if
                if (mod(axis%index_delta,axis%step)/=0) then
                    info%status=distance_disjoint
                    return
                end if
                d=axis%index_delta/axis%step
                if (axis%trips>=0.and.abs(d)>=axis%trips) then
                    info%status=distance_disjoint
                    return
                end if
                axis%distance=d
                axis%known=.true.
                if (d/=0) same_header=.false.
            end associate
        end do
        if (all(info%axes%known)) info%status=distance_candidate
        info%partial=info%status==distance_unknown.and.any(info%axes%constrained)
    end subroutine
end module loop_distances
