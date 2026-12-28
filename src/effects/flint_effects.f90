! Storage descriptions are relative to the semantic view of the query.
! Multiple events (e.g. OUT entry and body) share one subject.
module flint_effects
    use local_lifetimes, only: lifetime_cache
    use storage_layouts, only: storage_layout
    use declarations, only: span
    use type_facts, only: reference_binding, type_fact
    use expressions, only: expression_tree
    use region_model, only: region_list
    use macro_records, only: snapshot_id, initial_snapshot
    implicit none
    private
    public :: effect_workspace, statement_effects, effect_subject, effect_event, effect_selection
    public :: effect_control, subscript_range
    integer, parameter, public :: condition_true=1, condition_false=2, mask_true=3, mask_false=4, &
        loop_iteration=5, selected_arm=6, concurrent_iteration=7
    integer, parameter, public :: locality_index=1, locality_local=2, locality_init=3, locality_shared=4, locality_reduce=5
    integer, parameter, public :: select_component=1, select_index=2, select_range=3, select_vector=4, &
        select_image=5, select_indirect=6, select_unknown=7
    integer, parameter, public :: effect_read=1, effect_define=2, effect_undefine=3, effect_allocate=4, &
        effect_deallocate=5, effect_associate=6, effect_disassociate=7, effect_invalidate=8, effect_invoke=9, &
        effect_target=10, effect_shape=11, effect_presence=12, effect_allocation=13, effect_association=14, &
        effect_io=15, effect_sync=16, effect_finalize=17, effect_ieee=18
    integer, parameter, public :: effect_type=19, effect_length=20, effect_pending=21, effect_wait=22
    integer, parameter, public :: effect_random=23, effect_clock=24, effect_environment=25, effect_command=26, &
        effect_transfer=27
    integer, parameter, public :: phase_evaluate=1, phase_entry=2, phase_body=3, phase_success=4, phase_error=5
    integer, parameter, public :: phase_iteration=6
    integer, parameter, public :: phase_completion=7, phase_eof=8, phase_eor=9
    integer, parameter, public :: phase_iteration_end=10, phase_termination=11
    integer, parameter, public :: phase_initial=12
    integer, parameter, public :: evidence_direct=1, evidence_interface=2, evidence_intrinsic=3, evidence_implicit=4
    integer, parameter, public :: gap_syntax=1, gap_identity=2, gap_interface=4, gap_body=8, gap_implicit=16, &
        gap_control=32, gap_io=64, gap_intrinsic=128, gap_statement=256, gap_alias=512, gap_environment=1024

    type effect_control
        integer :: opening=0, statement=0, kind=0
        integer :: index_token=0 ! counted DO variable in the header
    end type
    ! Zero stride means no established constant range. Preserve the
    ! written direction, including descending and empty sections.
    type subscript_range
        integer :: lower=0,upper=0,stride=0
    contains
        procedure :: empty
    end type
    type effect_selection
        integer :: kind=0
        type(span) :: tokens
        type(subscript_range) :: bounds
        ! Nonzero for offsets relative to a named integer constant.
        integer :: origin=0
        ! Scalar loop-relative index. Keep bounds unknown: the index
        ! is stable only within this iteration, unlike a PARAMETER.
        integer :: loop_opening=0, index_token=0, offset=0
    end type
    type effect_subject
        type(reference_binding) :: root
        type(span) :: tokens
        integer :: token=0, role=0, image=0, alias=0
        integer :: first=1,last=0
        ! A direct actual with a selected user interface. The callee is
        ! a local opening or a linked owner, in the index's identity space.
        integer :: callee=0, dummy=0
        logical :: by_value=.false.
        logical :: selected=.false., indirect=.false., selector=.false.
        integer :: rank=-1
        integer :: locality=0, local_token=0, construct=0
        integer :: storage_group=0
        integer :: storage_sequence=0,storage_offset=-1,storage_units=-1
        ! Allocation target (possibly a component), with no derived-type
        ! finalization or coarray synchronization of its own.
        logical :: intrinsic_allocatable=.false.
    end type
    type effect_event
        integer :: operation=0, subject=0, phase=phase_evaluate, evidence=evidence_direct
        integer :: dummy=0, guard=0
        logical :: possible=.false., masked=.false.
        integer :: depth=0
    end type
    type statement_effects
        type(snapshot_id) :: snapshot=initial_snapshot
        integer :: statement=0, count=0, nsubjects=0, gaps=0
        ! Single-line IF test only; -1 when no separate test was analyzed.
        integer :: condition_gaps=-1
        ! Keep arithmetic separate from other sources of gap_environment.
        logical :: ieee_condition=.false., ieee_action=.false., other_environment=.false.
        type(effect_event), allocatable :: events(:)
        type(effect_subject), allocatable :: subjects(:)
        type(effect_selection), allocatable :: selections(:)
        integer :: nselections=0
        type(effect_control), allocatable :: controls(:)
        integer :: ncontrols=0
        integer :: unit_number=-1, transfer_id=0
        logical :: allocation_gap_only=.false.
        ! Standalone CALL with single-token actuals (no nested expressions).
        logical :: simple_call=.false.
        ! All missing bodies are validated pure function references.
        logical :: pure_function_gap_only=.false.
    contains
        procedure :: complete
        procedure :: storage_gaps
        procedure :: copy_active
        procedure :: add_subject
        procedure :: select_part
        procedure :: add_control
        procedure :: append
    end type
    type effect_workspace
        type(lifetime_cache) :: lifetimes
        type(region_list) :: regions
        type(expression_tree) :: tree
        type(type_fact), allocatable :: facts(:)
        type(reference_binding), allocatable :: refs(:)
        integer, allocatable :: access(:), slots(:)
        logical, allocatable :: selectors(:), unmasked(:)
        type(snapshot_id) :: snapshot=initial_snapshot
        integer, allocatable :: arm(:)
        type(snapshot_id) :: storage_snapshot=initial_snapshot
        integer, allocatable :: groups(:)
        type(storage_layout), allocatable :: layouts(:)
    end type
contains
    pure logical function empty(self)
        class(subscript_range), intent(in) :: self
        empty=(self%stride>0.and.self%lower>self%upper).or.(self%stride<0.and.self%lower<self%upper)
    end function

    logical function complete(self)
        class(statement_effects), intent(in) :: self
        complete=self%gaps==0
    end function

    ! Possible IEEE state changes are relevant to reordering, but do
    ! not themselves redefine an object. Retain every other gap.
    pure integer function storage_gaps(self,condition) result(gaps)
        class(statement_effects), intent(in) :: self
        logical, intent(in) :: condition
        gaps=self%gaps
        if (condition.and.self%condition_gaps>=0) gaps=self%condition_gaps
        if (self%other_environment) return
        if (self%ieee_condition.or.self%ieee_action) gaps=iand(gaps,not(gap_environment))
    end function

    ! Preserve a statement across workspace reuse. Intrinsic assignment
    ! would also copy spare slots left by the largest statement so far.
    subroutine copy_active(self,copy)
        class(statement_effects), intent(in) :: self
        type(statement_effects), intent(out) :: copy
        copy%snapshot=self%snapshot
        copy%statement=self%statement
        copy%gaps=self%gaps
        copy%condition_gaps=self%condition_gaps
        copy%ieee_condition=self%ieee_condition
        copy%ieee_action=self%ieee_action
        copy%other_environment=self%other_environment
        copy%unit_number=self%unit_number
        copy%transfer_id=self%transfer_id
        copy%allocation_gap_only=self%allocation_gap_only
        copy%simple_call=self%simple_call
        copy%pure_function_gap_only=self%pure_function_gap_only
        copy%count=self%count
        copy%nsubjects=self%nsubjects
        copy%nselections=self%nselections
        copy%ncontrols=self%ncontrols
        if (self%count>0) copy%events=self%events(:self%count)
        if (self%nsubjects>0) copy%subjects=self%subjects(:self%nsubjects)
        if (self%nselections>0) copy%selections=self%selections(:self%nselections)
        if (self%ncontrols>0) copy%controls=self%controls(:self%ncontrols)
    end subroutine

    subroutine add_control(self,opening,statement,kind)
        class(statement_effects), intent(inout) :: self
        integer, intent(in) :: opening,statement,kind
        type(effect_control), allocatable :: more(:)
        if (.not.allocated(self%controls)) allocate(self%controls(4))
        if (self%ncontrols==size(self%controls)) then
            allocate(more(2*self%ncontrols))
            more(:self%ncontrols)=self%controls
            call move_alloc(more,self%controls)
        end if
        self%ncontrols=self%ncontrols+1
        self%controls(self%ncontrols)=effect_control(opening,statement,kind)
    end subroutine

    subroutine add_subject(self,item)
        class(statement_effects), intent(inout) :: self
        type(effect_subject), intent(in) :: item
        type(effect_subject), allocatable :: more(:)
        if (.not.allocated(self%subjects)) allocate(self%subjects(8))
        if (self%nsubjects==size(self%subjects)) then
            allocate(more(2*self%nsubjects))
            more(:self%nsubjects)=self%subjects
            call move_alloc(more,self%subjects)
        end if
        self%nsubjects=self%nsubjects+1
        self%subjects(self%nsubjects)=item
    end subroutine

    subroutine select_part(self,kind,first,last)
        class(statement_effects), intent(inout) :: self
        integer, intent(in) :: kind,first,last
        type(effect_selection), allocatable :: more(:)
        if (.not.allocated(self%selections)) allocate(self%selections(8))
        if (self%nselections==size(self%selections)) then
            allocate(more(2*self%nselections))
            more(:self%nselections)=self%selections
            call move_alloc(more,self%selections)
        end if
        self%nselections=self%nselections+1
        self%selections(self%nselections)=effect_selection(kind,span(first,last))
    end subroutine

    subroutine append(self,item)
        class(statement_effects), intent(inout) :: self
        type(effect_event), intent(in) :: item
        type(effect_event), allocatable :: more(:)
        if (.not.allocated(self%events)) allocate(self%events(8))
        if (self%count==size(self%events)) then
            allocate(more(2*self%count))
            more(:self%count)=self%events
            call move_alloc(more,self%events)
        end if
        self%count=self%count+1
        self%events(self%count)=item
    end subroutine
end module
