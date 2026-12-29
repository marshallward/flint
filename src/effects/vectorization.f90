! Source-level review priorities. Only the compiler can report the SIMD
! code it generated for a particular target and set of options.
module vectorization
    use control_flow, only: flow_graph
    use flint_semantics, only: semantic_index
    use data_dependencies, only: data_graph, data_edge, indexed_access
    use loop_dependencies, only: analyze_dependencies, loop_summary
    use loop_distances, only: distance_info, read_axes
    implicit none
    private
    public :: analyze_vectorization, vector_advice, vector_axis, element_update

    type vector_axis
        integer :: index_token, step, trips
        integer :: first=0, later=0, later_example=0, later_dimension=0
        logical :: indexed_write=.false.
        character(20) :: pattern='untracked'
    end type
    type vector_advice
        character(24) :: priority
        character(:), allocatable :: recommendation
        type(vector_axis), allocatable :: axes(:)
        logical :: ieee, incoming, nested, read_only_alias
    end type
contains
    subroutine analyze_vectorization(idx,g,deps,loops,advice,file_id,strict_ieee)
        type(semantic_index), intent(inout) :: idx
        type(flow_graph), intent(in) :: g
        type(data_graph), intent(out) :: deps
        type(loop_summary), allocatable, intent(out) :: loops(:)
        type(vector_advice), allocatable, intent(out) :: advice(:)
        integer, optional, intent(in) :: file_id
        logical, optional, intent(in) :: strict_ieee
        type(indexed_access), allocatable :: accesses(:)
        type(distance_info) :: controls
        integer :: i,j,opening
        logical :: strict
        strict=.false.
        if (present(strict_ieee)) strict=strict_ieee
        call analyze_dependencies(idx,g,deps,loops,file_id,accesses)
        if (.not.allocated(loops)) return
        allocate(advice(size(loops)))
        do i=1,size(loops)
            opening=g%actions(loops(i)%header)%statement
            call read_axes(idx%context,idx%items,opening,opening,controls)
            associate(item=>advice(i))
                item%nested=.false.
                if (i<size(loops)) item%nested=g%actions(loops(i+1)%header)%statement<idx%items(opening)%closing
                item%ieee=any(loops(i)%warnings%reason=='ieee-environment')
                item%incoming=any(loops(i)%warnings%reason=='incoming-scalar')
                item%read_only_alias=any(loops(i)%warnings%reason=='read-only-alias')
                if (allocated(controls%axes)) then
                    allocate(item%axes(size(controls%axes)))
                    do j=1,size(item%axes)
                        associate(axis=>controls%axes(j))
                            item%axes(j)=vector_axis(axis%index_token,axis%step,axis%trips)
                        end associate
                        call count_subscripts(item%axes(j),accesses)
                    end do
                else
                    allocate(item%axes(0))
                end if
                call recommend(loops(i),deps,item,strict)
            end associate
        end do
    end subroutine

    subroutine count_subscripts(axis,accesses)
        type(vector_axis), intent(inout) :: axis
        type(indexed_access), intent(in) :: accesses(:)
        integer :: j
        do j=1,size(accesses)
            associate(a=>accesses(j))
                if (a%index_token/=axis%index_token) cycle
                axis%indexed_write=axis%indexed_write.or.a%write
                if (a%dimension==1) then
                    axis%first=axis%first+1
                else
                    axis%later=axis%later+1
                    if (axis%later_example==0) then
                        axis%later_example=a%token
                        axis%later_dimension=a%dimension
                    end if
                end if
            end associate
        end do
        if (axis%first+axis%later==0) return
        if (axis%later>0.and.axis%first>0) then
            axis%pattern='mixed-dimensions'
        else if (axis%later>0) then
            axis%pattern='later-dimension'
        else if (axis%step==0) then
            axis%pattern='unknown-step'
        else if (axis%step==1.or.axis%step==-1) then
            axis%pattern='first-unit-step'
        else
            axis%pattern='first-nonunit-step'
        end if
    end subroutine

    ! A shifted stencil can also have a RAW edge to the same statement.
    ! Only a repeated element has an omitted iteration coordinate.
    elemental logical function element_update(edge)
        type(data_edge), intent(in) :: edge
        element_update=edge%kind=='RAW'.and.edge%source==edge%target.and.allocated(edge%axes)
        if (element_update) element_update=any(.not.edge%axes%constrained)
    end function

    subroutine recommend(loop,deps,item,strict)
        type(loop_summary), intent(in) :: loop
        type(data_graph), intent(in) :: deps
        type(vector_advice), intent(inout) :: item
        logical, intent(in) :: strict
        associate(issues=>loop%issues,axes=>item%axes)
            if (any(issues%reason=='unordered-conflict')) then
                item%priority='conflict'
                item%recommendation='Check conflicting DO CONCURRENT accesses before assuming independent iterations.'
            else if (size(loop%carried)>0) then
                item%priority='dependency'
                item%recommendation='Trace the carried values below before reordering iterations.'
                if (any(element_update(deps%edges(loop%carried)))) &
                    item%recommendation='Check repeated array updates for reductions before reordering iterations.'
            else if (size(issues)>0) then
                item%priority='unresolved'
                if (any(issues%reason=='alias-unknown').or.any(issues%cause=='array-pointer').or. &
                    any(issues%cause=='array-target')) then
                    item%recommendation='Check whether the referenced arrays or pointers can share storage.'
                else if (any(issues%reason=='control-transfer')) then
                    item%recommendation='Check which iterations can exit early or skip work.'
                else if (any(issues%cause=='array-call-argument')) then
                    item%recommendation='Inspect the called procedure for reads and writes through its arguments.'
                else if (any(issues%reason=='unknown-step').or.any(issues%reason=='unsupported-loop')) then
                    item%recommendation='Establish the loop bounds and step before assessing SIMD.'
                else
                    item%recommendation='Resolve the reported effects and access uncertainties before assuming independence.'
                end if
            else if (any(axes%trips==0).or.all(axes%trips==1)) then
                item%priority='no-repetition'
                item%recommendation='At most one iteration can run; look for SIMD work in another loop.'
            else if (item%nested) then
                item%priority='outer-loop'
                item%recommendation='Check the inner loop first and compare which index varies the first subscript.'
            else if (.not.any(axes%indexed_write)) then
                item%priority='inspect-work'
                item%recommendation='No tracked element write varies with this index. Inspect the work per iteration.'
            else if (.not.any(axes%indexed_write.and.axes%pattern=='first-unit-step'.and.axes%trips/=1)) then
                item%priority='review-access'
                item%recommendation='Check stride and layout. Fortran stores the first subscript fastest in contiguous arrays.'
            ! Preserve all evidence. Only the broad IEEE warning is
            ! informational by default, even alongside other warnings.
            else if (any(strict.or.loop%warnings%reason/='ieee-environment')) then
                item%priority='review-warnings'
                item%recommendation='Check the warnings below, then compare with compiler vectorization remarks.'
            else
                item%priority='check-compiler'
                item%recommendation='Check compiler vectorization remarks and benchmark with representative trip counts.'
            end if
        end associate
    end subroutine
end module vectorization
