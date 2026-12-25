! Direct syntactic accesses. A role describes a use at this site, not
! a guarantee of execution or an interprocedural effect summary.
module expression_access
    use expressions, only: access_part
    use expressions, only: expression_tree, component_node, reference_node, keyword_node, type_spec_node, name_node, &
        defined_unary, defined_binary, coindexed_node, image_node, stat_node, notify_node
    use type_facts, only: reference_binding, type_fact
    use binding_maps, only: data_binding, procedure_binding, intrinsic_binding, complex_part_binding, type_parameter_binding
    use declared_types, only: unknown, derived
    use flint_roles, only: role_access, role_acquired_lock, role_action, role_advance, role_allocate, role_argument, &
        role_assigned_label, role_association, role_asynchronous, role_bind_name, role_blank, role_callee, &
        role_case_lower, role_case_upper, role_case_value, role_condition, role_convert, role_cosubscript, &
        role_data_object, role_data_repeat, role_data_value, role_deallocate, role_decimal, role_delim, role_direct, &
        role_encoding, role_errmsg, role_event_variable, role_exist, role_file, role_fmt, role_form, &
        role_format, role_formatted, role_goto_index, role_id, role_image_set, role_initializer, role_input, &
        role_inquiry_result, role_iolength, role_iomsg, role_iostat, role_kind, role_label_variable, role_leading_zero, &
        role_length, role_lhs, role_lock_variable, role_loop_end, role_loop_start, role_loop_step, role_loop_variable, &
        role_lower_bound, role_lower_cobound, role_mask, role_mold, role_name, role_named, role_new_index, &
        role_newunit, role_nextrec, role_none, role_notify, role_notify_variable, role_nullify, role_number, &
        role_opened, role_output, role_pad, role_parameter, role_pause_code, role_pending, role_pointer, role_pos, &
        role_position, role_quiet, role_rank, role_read, role_readwrite, role_rec, role_recl, role_return_code, &
        role_rhs, role_round, role_select_case, role_select_source, role_selector, role_sequential, role_sign, &
        role_size, role_source, role_stat, role_status, role_stop_code, role_stream, role_target, role_team, &
        role_team_association, role_team_number, role_team_variable, role_type_parameter, role_type_source, &
        role_unformatted, role_unit, role_until_count, role_upper_bound, role_upper_cobound, role_wait_id, role_write
    implicit none
    private
    public :: classify_access, access_label, root_access, write_value
    public :: read_value, base, call_site, actual, uncertain, allocate_object, deallocate_object, pointer, target, update
    public :: image_token
    public :: occurrence, statement_access, writer_table, access_part, reason_label, dependency_kind
    integer, parameter :: read_value=1,write_value=2,base=3,call_site=4,actual=5,uncertain=6, &
                          allocate_object=7,deallocate_object=8,pointer=9,target=10,associate_name=11,type_name=12,update=13
    character(12), parameter :: access_label(*)=[character(12)::'read','write','base','call','argument','unknown', &
        'allocate','deallocate','pointer','target','association','type','update']
    integer, parameter :: missing=1, ambiguous=2, effect=3, callee=4, unit=5
    character(20), parameter :: reason_label(0:*)=[character(20)::'','missing_binding','ambiguous_reference', &
        'argument_effect','call_target','unknown_access']
    type occurrence
        integer :: token,mode,reason,alias,index,previous=0
        integer :: role = role_none
        type(reference_binding) :: binding
        logical :: selector=.false.
        integer :: image_token=0
        ! A missing lexical identity can be investigated by spelling.
        ! A component instead needs the type of its parent designator.
        logical :: needs_lookup=.false.
    end type
    type statement_access
        type(occurrence), allocatable :: items(:)
        integer :: count=0,destination=0,unresolved=0
        logical :: parsed=.true.,simple=.true.
    contains
        procedure :: reset
        procedure :: append
    end type
    ! One entry per semantic token, indexed by the local declaration.
    ! A barrier invalidates all prior writers in constant time.
    type writer_table
        integer, allocatable :: last(:)
        integer :: barrier=0
    contains
        procedure :: connect
    end type
contains
    ! Identify the selector on this part or a preceding part. A name
    ! inside a subscript or a specifier belongs to its own designator.
    integer function image_token(tree,id) result(t)
        type(expression_tree), intent(in) :: tree
        integer, intent(in) :: id
        integer :: part,p,k
        t=0
        if (.not.tree%has_images) return
        part=access_part(tree,id)
        p=tree%nodes(part)%parent
        if (p==0) return
        select case(tree%nodes(p)%kind)
        case (coindexed_node)
            t=tree%nodes(p)%token
        case (component_node)
            k=tree%nodes(p)%child
            do while(k/=part)
                if (tree%nodes(k)%kind==coindexed_node) t=tree%nodes(k)%token
                k=tree%nodes(k)%next
            end do
        end select
    end function

    subroutine reset(self)
        class(statement_access), intent(inout) :: self
        self%count=0
        self%destination=0
        self%unresolved=0
        self%parsed=.true.
        self%simple=.true.
    end subroutine

    subroutine append(self,tree,bindings,facts,role,access,selectors)
        class(statement_access), intent(inout) :: self
        type(expression_tree), intent(in) :: tree
        type(reference_binding), intent(in) :: bindings(:)
        type(type_fact), intent(in) :: facts(:)
        integer, intent(in) :: role
        integer, intent(in) :: access(:)
        logical, intent(in) :: selectors(:)
        type(occurrence), allocatable :: more(:)
        integer :: i,j,p,reason
        logical :: known
        if (role /= role_lhs.and.role /= role_rhs) self%simple=.false.
        do i=1,tree%count
            select case(tree%nodes(i)%kind)
            case (defined_unary,defined_binary,coindexed_node)
                self%simple=.false.
            end select
            if (tree%nodes(i)%kind/=name_node) cycle
            if (bindings(i)%kind==complex_part_binding.or.bindings(i)%kind==type_parameter_binding) then
                self%simple=.false.
                cycle
            end if
            j=access_part(tree,i)
            associate(b=>bindings(j),f=>facts(i))
                known=b%declaration_token/=0.or.b%object_slot/=0.or.b%local_function/=0.or. &
                      b%project_function/=0.or.b%project_subroutine/=0.or.b%local_subroutine/=0.or. &
                      b%kind==intrinsic_binding.or. &
                      f%associate_token/=0.or.f%index_token/=0
                reason=0
                if (.not.known) reason=missing
                select case(access(i))
                case (call_site)
                    if (.not.known) reason=callee
                case (uncertain)
                    reason=merge(ambiguous,unit,j/=i)
                case (actual)
                    p=tree%nodes(j)%parent
                    do while(p/=0)
                        if (tree%nodes(p)%kind/=keyword_node.and.tree%nodes(p)%kind/=component_node) exit
                        p=tree%nodes(p)%parent
                    end do
                    if (known) then
                        reason=effect
                        if (p/=0) then
                            if (bindings(p)%kind==intrinsic_binding) reason=0
                        end if
                    end if
                end select
                if (.not.allocated(self%items)) allocate(self%items(8))
                if (self%count==size(self%items)) then
                    allocate(more(2*self%count))
                    more(:self%count)=self%items
                    call move_alloc(more,self%items)
                end if
                self%count=self%count+1
                self%items(self%count)=occurrence(tree%nodes(i)%token,access(i),reason,f%associate_token, &
                    f%index_token,role=role,binding=b)
                self%items(self%count)%selector=selectors(i)
                self%items(self%count)%image_token=image_token(tree,i)
                if (.not.known) self%items(self%count)%needs_lookup=tree%component_parent(j)==0
                if (reason/=0) self%unresolved=self%unresolved+1
                if (role == role_lhs.and.access(i)==write_value.and..not.selectors(i)) self%destination=self%count
                if (b%declaration_token==0.or.f%rank/=0.or.f%category==unknown.or.f%category==derived.or. &
                    (access(i)/=read_value.and.access(i)/=write_value).or.j/=i) self%simple=.false.
            end associate
        end do
    end subroutine

    function dependency_kind(item) result(kind)
        type(occurrence), intent(in) :: item
        character(12) :: kind
        kind=access_label(item%mode)
        if (item%mode/=read_value) return
        if (item%selector) then
            kind='selector'
            return
        end if
        select case(item%role)
        case (role_lhs)
            kind='selector'
        case (role_condition)
            kind='condition'
        case default
            kind='value'
        end select
    end function

    subroutine connect(self,uses,s,ntokens,straight)
        class(writer_table), intent(inout) :: self
        type(statement_access), intent(inout) :: uses
        integer, intent(in) :: s,ntokens
        logical, intent(in) :: straight
        integer :: i,t
        if (.not.straight.or..not.uses%parsed.or..not.uses%simple.or.uses%destination==0) then
            self%barrier=s
            return
        end if
        if (.not.allocated(self%last)) allocate(self%last(ntokens),source=0)
        ! All reads precede the update, including x = x + 1.
        do i=1,uses%count
            if (uses%items(i)%mode/=read_value) cycle
            t=uses%items(i)%binding%declaration_token
            if (self%last(t)>self%barrier) uses%items(i)%previous=self%last(t)
        end do
        self%last(uses%items(uses%destination)%binding%declaration_token)=s
    end subroutine

    ! Cover every role explicitly. A new definition site must never
    ! silently acquire read access just because it is absent here.
    integer function root_access(role) result(mode)
        integer, intent(in) :: role
        select case(role)
        case (role_lhs, role_input, role_stat, role_notify, role_errmsg, role_iostat, role_iomsg, role_size, role_id, &
              role_loop_variable, role_team_variable, role_acquired_lock, role_data_object, role_newunit, &
              role_iolength, role_inquiry_result, role_nullify, role_label_variable)
            mode=write_value
        case (role_lock_variable, role_event_variable, role_notify_variable)
            mode=update
        case (role_allocate)
            mode=allocate_object
        case (role_deallocate)
            mode=deallocate_object
        case (role_pointer)
            mode=pointer
        case (role_target)
            mode=target
        case (role_association, role_team_association)
            mode=associate_name
        case (role_argument)
            mode=actual
        case (role_callee)
            mode=call_site
        case (role_unit, role_mold, role_type_source, role_select_source)
            mode=uncertain
        case (role_access, role_action, role_advance, role_assigned_label, role_asynchronous, role_bind_name, &
              role_blank, role_case_lower, role_case_upper, role_case_value, role_condition, role_convert, &
              role_cosubscript, role_data_repeat, role_data_value, role_decimal, role_delim, role_direct, &
              role_encoding, role_exist, role_file, role_fmt, role_form, role_format, role_formatted, &
              role_goto_index, role_image_set, role_initializer, role_kind, role_leading_zero, role_length, &
              role_loop_end, role_loop_start, role_loop_step, role_lower_bound, role_lower_cobound, role_mask, &
              role_name, role_named, role_new_index, role_nextrec, role_number, role_opened, role_output, role_pad, &
              role_parameter, role_pause_code, role_pending, role_pos, role_position, role_quiet, role_rank, role_read, &
              role_readwrite, role_rec, role_recl, role_return_code, role_rhs, role_round, role_select_case, &
              role_selector, role_sequential, role_sign, role_source, role_status, role_stop_code, role_stream, &
              role_team, role_team_number, role_type_parameter, role_unformatted, role_until_count, role_upper_bound, &
              role_upper_cobound, role_wait_id, role_write)
            mode = read_value
        case default
            error stop 'expression_access: unknown expression role'
        end select
    end function root_access

    subroutine classify_access(tree,bindings,role,access,selectors)
        type(expression_tree), intent(in) :: tree
        type(reference_binding), intent(in) :: bindings(:)
        integer, intent(in) :: role
        integer, allocatable, intent(inout) :: access(:)
        logical, optional, allocatable, intent(inout) :: selectors(:)
        integer :: i,c,mode
        if (tree%root==0) return
        if (allocated(access)) then
            if (size(access)<tree%count) deallocate(access)
        end if
        if (.not.allocated(access)) allocate(access(2*tree%count))
        if (present(selectors)) then
            if (allocated(selectors)) then
                if (size(selectors)<tree%count) deallocate(selectors)
            end if
            if (.not.allocated(selectors)) allocate(selectors(size(access)))
            selectors(tree%root)=.false.
        end if
        mode = root_access(role)
        ! Preorder: pass the enclosing use down the designator only.
        ! A selector inside a written object is still a value expression.
        i=tree%root
        access(i)=mode
        do
            associate(n=>tree%nodes(i))
                c=n%child
                do while(c/=0)
                    mode=read_value
                    if (present(selectors)) selectors(c)=selectors(i)
                    select case(n%kind)
                    case (component_node)
                        mode=merge(base,access(i),tree%nodes(c)%next/=0)
                        if (tree%nodes(c)%next/=0) then
                            select case(bindings(tree%nodes(c)%next)%kind)
                            case (complex_part_binding)
                                mode=access(i)
                            case (type_parameter_binding)
                                mode=read_value
                            end select
                        end if
                    case (coindexed_node)
                        if (c==n%child) mode=access(i)
                    case (image_node)
                        if (present(selectors)) selectors(c)=.true.
                    case (stat_node,notify_node)
                        mode=write_value
                    case (keyword_node)
                        mode=access(i)
                    case (type_spec_node)
                        mode=type_name
                    case (reference_node)
                        if (c==n%child) then
                            mode=access(i)
                            select case(bindings(i)%kind)
                            case (procedure_binding,intrinsic_binding)
                                mode=call_site
                            case (data_binding)
                            case default
                                if (mode==read_value.or.mode==actual) mode=uncertain
                            end select
                        else if (bindings(i)%kind==data_binding.or.access(i)==write_value) then
                            if (present(selectors)) selectors(c)=.true.
                        else
                            mode=actual
                        end if
                    end select
                    access(c)=mode
                    c=tree%nodes(c)%next
                end do
                if (n%child/=0) then
                    i=n%child
                    cycle
                end if
            end associate
            do while(tree%nodes(i)%next==0)
                i=tree%nodes(i)%parent
                if (i==0) return
            end do
            i=tree%nodes(i)%next
        end do
    end subroutine
end module
