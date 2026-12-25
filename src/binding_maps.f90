! Bindings of project occurrences and projection back to physical source.
module binding_maps
    use semantic_views, only: semantic_source, occurrence_set
    use macro_records, only: snapshot_id, initial_snapshot
    implicit none
    private
    public :: binding_result, binding_map, unbound, data_binding, procedure_binding, intrinsic_binding, &
              indirect_binding, type_binding, ambiguous_binding, opaque_binding
    integer, parameter :: unbound=0, data_binding=1, procedure_binding=2, intrinsic_binding=3, &
                          indirect_binding=4, type_binding=5, ambiguous_binding=6, opaque_binding=7
    integer, parameter, public :: complex_part_binding=8, type_parameter_binding=9
    integer, parameter, public :: projected=1, uncovered=2, unresolved=3, conflicting=4, nonprojectable=5
    ! Identity is relative to one analysis: local scope and declarator
    ! for streaming queries, linked unit and object slot for project queries.
    ! For an opaque typed import, a positive owner/entity pair addresses
    ! the named USE item, never a declaration or an object slot.
    type binding_result
        integer :: kind=unbound,owner=0,entity=0,numeric=0,declaration=0
    contains
        procedure :: callable
    end type
    type binding_map
        ! Only candidate occurrences need a result. Zero means local lookup.
        type(snapshot_id) :: snapshot=initial_snapshot
        ! A successful projection can have zero sites. Only a default
        ! (local-only) map is independent of the semantic snapshot.
        logical :: linked=.false.
        integer, allocatable :: slot(:)
        type(binding_result), allocatable :: answers(:)
    contains
        procedure :: valid_for
        procedure :: at
        procedure :: project_binding
    end type
contains
    pure logical function valid_for(self,view)
        class(binding_map), intent(in) :: self
        type(semantic_source), intent(in) :: view
        valid_for=.not.self%linked
        if (self%linked) valid_for=allocated(view%stmt).and.self%snapshot%matches(view%snapshot)
    end function

    pure subroutine at(self,t,answer,covered)
        class(binding_map), intent(in) :: self
        integer, intent(in) :: t
        type(binding_result), intent(out) :: answer
        logical, intent(out) :: covered
        covered=.false.
        if (.not.allocated(self%slot)) return
        if (t<1.or.t>size(self%slot)) return
        if (self%slot(t)==0) return
        covered=.true.
        answer=self%answers(self%slot(t))
    end subroutine

    ! No local guess here: a repeated argument must have the same known
    ! binding at every use. Never publish a partial answer on failure.
    pure subroutine project_binding(self,hits,answer,status)
        class(binding_map), intent(in) :: self
        type(occurrence_set), intent(in) :: hits
        type(binding_result), intent(out) :: answer
        integer, intent(out) :: status
        type(binding_result) :: first,current
        integer :: i
        logical :: covered
        status=nonprojectable
        if (.not.self%linked.or.hits%opaque.or..not.self%snapshot%matches(hits%snapshot)) return
        if (.not.allocated(hits%tokens)) return
        if (size(hits%tokens)==0) return
        status=projected
        do i=1,size(hits%tokens)
            call self%at(hits%tokens(i),current,covered)
            if (.not.covered) then
                status=uncovered
                return
            end if
            select case(current%kind)
            case (unbound,ambiguous_binding,opaque_binding)
                status=unresolved
            case default
                if (first%kind==unbound) then
                    first=current
                else if (current%kind/=first%kind.or.current%owner/=first%owner.or.current%entity/=first%entity) then
                    if (status==projected) status=conflicting
                end if
            end select
        end do
        if (status==projected) answer=first
    end subroutine

    pure logical function callable(self)
        class(binding_result), intent(in) :: self
        callable=self%kind==procedure_binding.or.self%kind==intrinsic_binding.or.self%kind==indirect_binding
    end function
end module binding_maps
