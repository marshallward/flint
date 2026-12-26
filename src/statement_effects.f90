submodule (flint_semantics) statement_effect_analysis
    use flint_effects, only: effect_event, effect_subject, effect_read, effect_define, effect_undefine, &
        effect_allocate, effect_deallocate, effect_associate, effect_disassociate, effect_invalidate, &
        effect_invoke, effect_target, effect_shape, effect_presence, effect_allocation, effect_association, &
        effect_io, effect_sync, effect_finalize, effect_ieee, phase_evaluate, phase_entry, phase_body, &
        phase_success, phase_error, phase_iteration, evidence_direct, evidence_interface, evidence_intrinsic, evidence_implicit, &
        gap_syntax, gap_identity, gap_interface, gap_body, gap_implicit, gap_control, gap_io, gap_intrinsic, &
        gap_statement, gap_alias, gap_environment
    use expression_access, only: read_value, write_value, base, call_site, actual, uncertain, allocate_object, &
        deallocate_object, pointer_access=>pointer, target_access=>target, update
    use expressions, only: keyword_node, conditional_node, defined_unary, defined_binary, implied_do_node, &
        power, multiply, divide, array_node, logical_and, logical_or, group_node
    use flint_roles, only: role_condition, role_mask, role_lhs, role_rhs, role_nullify, role_input, role_unit, role_iomsg, &
        role_errmsg, role_newunit, role_id, role_iostat, role_stat, role_source, role_loop_variable, role_target, &
        role_association
    use flint_statements, only: stmt_where_stmt, stmt_where, stmt_if, stmt_nullify, stmt_do, stmt_branch, &
        stmt_select, stmt_guard, stmt_forall, stmt_forall_stmt, stmt_critical, stmt_change, stmt_end_construct, &
        stmt_allocate, stmt_deallocate, stmt_read, stmt_write, stmt_endfile, stmt_lock, stmt_notify_wait
    use binding_maps, only: intrinsic_binding
    use declared_types, only: derived, unknown, whole, string_type, floating, cmplx_type, is_constant,declared_entity,is_procedure
    use flint_statements, only: stmt_declaration,stmt_exit,stmt_cycle,stmt_type,stmt_data
    use flint_effects, only: phase_initial
    use token_syntax, only: token_word
    use scope_syntax, only: read_link
    use type_facts, only: selector
    use procedure_resolution, only: visible_intrinsic
    use intrinsic_catalog, only: intrinsic_id, procedures, size_check, shape_check, lbound_check, ubound_check, &
        present_check, allocated_check, associated_check, rank_check, forms, contextual, elemental_function
    use intrinsic_arguments, only: argument_map, match_arguments, matched
    use flint_effects, only: select_component, select_index, select_range, select_vector, select_image, &
        select_indirect, select_unknown
    use flint_effects, only: effect_control, condition_true, condition_false, mask_true, mask_false, &
        loop_iteration, selected_arm
    use flint_statements, only: stmt_associate, stmt_block, stmt_if_stmt, stmt_return, stmt_end, stmt_procedure, stmt_interface
    use control_syntax, only: control_header, read_control, loop_control, read_loop
    use array_specs, only: literal_bound
    use flint_effects, only: subscript_range
    use flint_effects, only: effect_type, effect_length, effect_pending, effect_wait, phase_completion, phase_eof, phase_eor
    use flint_statements, only: stmt_wait
    use flint_roles, only: role_size, role_iolength, role_inquiry_result, role_asynchronous
    use intrinsic_catalog, only: kind_check, huge_check, length_check, no_rule, no_check, numeric_reduction, &
        logical_reduction, ordered_reduction, count_reduction, reshape_result, ieee_predicate
    use flint_statements, only: stmt_final
    use flint_roles, only: role_new_index
    use flint_effects, only: concurrent_iteration, locality_index, locality_local, locality_init, locality_shared, &
        locality_reduce, phase_iteration_end, phase_termination
    use flint_effects, only: effect_environment, effect_command, effect_transfer
    use intrinsic_actions, only: action_contract, intrinsic_contract, map_action, input, output, update_value, &
        message, status, move_from, move_to, callback, partial_update
    use declared_types, only: same_name, facts_for, declaration_facts, boolean
    use io_syntax, only: io_statement, io_control, read_io
    use flint_roles, only: role_format, role_output
    use flint_statements, only: stmt_namelist
    use declared_types, only: entity_ref
    use storage_association, only: storage_groups,locate_storage,select_element
    use flint_roles, only: role_wait_id
    use declarations, only: attribute_kind, attr_extends
    implicit none
contains
    ! Branch headers share a parent with the statements they govern. Save
    ! each immediate parent's active arm, before installing a new arm. Thus
    ! an ELSE IF also links back to the condition that had to fail first.
    subroutine index_arms(idx,work)
        class(semantic_index), intent(in) :: idx
        type(effect_workspace), intent(inout) :: work
        integer, allocatable :: active(:)
        integer :: n,i,p
        n=ubound(idx%scopes,1)
        if (allocated(work%arm)) then
            if (size(work%arm)==n.and.work%snapshot%matches(idx%context%snapshot)) return
            deallocate(work%arm)
        end if
        allocate(active(0:n),work%arm(n),source=0)
        do i=1,n
            p=idx%scopes(i)%parent
            work%arm(i)=active(p)
            select case(idx%scopes(i)%kind)
            case(stmt_branch,stmt_guard)
                if (p>0) active(p)=i
            end select
        end do
        work%snapshot=idx%context%snapshot
    end subroutine

    subroutine enclosing(idx,current,result,work,outer,masked)
        class(semantic_index), intent(in) :: idx
        integer, intent(in) :: current
        type(statement_effects), intent(inout) :: result
        type(effect_workspace), intent(inout) :: work
        integer, intent(out) :: outer
        logical, intent(out) :: masked
        type(effect_control) :: temp
        type(control_header) :: header
        type(loop_control) :: loop
        integer :: child,p,arm,i,j,kind,scope
        logical :: mask,testing
        outer=0
        masked=.false.
        result%ncontrols=0
        child=current
        scope=idx%scopes(current)%scope
        do
            p=idx%scopes(child)%parent
            if (p==0) exit
            kind=idx%scopes(p)%kind
            if (p==scope.and.kind/=stmt_block) exit
            if (p>=child.or.idx%scopes(p)%closing<child) then
                result%gaps=ior(result%gaps,gap_control)
                exit
            end if
            if (p==scope) scope=idx%scopes(p)%scope
            if (child==current.and.idx%scopes(child)%kind==stmt_end_construct) then
                child=p
                cycle
            end if
            select case(kind)
            case(stmt_if,stmt_where)
                call index_arms(idx,work)
                mask=kind==stmt_where
                masked=masked.or.mask
                testing=idx%scopes(child)%kind==stmt_branch
                arm=work%arm(child)
                if (outer==0) outer=merge(arm,p,arm/=0)
                do while(arm/=0)
                    header=read_control(idx%context,stmt_branch,idx%scopes(arm)%code,idx%context%stmt(arm+1))
                    if (.not.header%complete.or.(testing.and.header%contents%first==0)) &
                        result%gaps=ior(result%gaps,gap_control)
                    if (header%contents%first/=0) then
                        if (testing) then
                            call result%add_control(p,arm,merge(mask_false,condition_false,mask))
                        else
                            call result%add_control(p,arm,merge(mask_true,condition_true,mask))
                        end if
                    end if
                    testing=.true.
                    arm=work%arm(arm)
                end do
                header=read_control(idx%context,kind,idx%scopes(p)%code,idx%context%stmt(p+1))
                if (.not.header%complete) result%gaps=ior(result%gaps,gap_control)
                if (testing) then
                    call result%add_control(p,p,merge(mask_false,condition_false,mask))
                else
                    call result%add_control(p,p,merge(mask_true,condition_true,mask))
                end if
            case(stmt_do)
                if (outer==0) outer=p
                loop=read_loop(idx%context,idx%scopes(p)%code,idx%context%stmt(p+1))
                call result%add_control(p,p,merge(concurrent_iteration,loop_iteration,loop%concurrent/=0))
                if (.not.loop%complete.or.loop%concurrent/=0.or.loop%label/=0) result%gaps=ior(result%gaps,gap_control)
            case(stmt_select)
                if (idx%scopes(child)%kind/=stmt_guard) then
                    call index_arms(idx,work)
                    arm=work%arm(child)
                    if (arm==0) then
                        result%gaps=ior(result%gaps,gap_control)
                    else
                        if (outer==0) outer=arm
                        call result%add_control(p,arm,selected_arm)
                        header=read_control(idx%context,stmt_guard,idx%scopes(arm)%code,idx%context%stmt(arm+1))
                        if (.not.header%complete) result%gaps=ior(result%gaps,gap_control)
                    end if
                end if
            case(stmt_associate,stmt_block)
                ! A new name or local scope is not a predicate.
            case default
                result%gaps=ior(result%gaps,gap_control)
            end select
            child=p
        end do
        ! Events share a prefix, including the evaluation of an embedded IF.
        do i=1,result%ncontrols/2
            j=result%ncontrols-i+1
            temp=result%controls(i)
            result%controls(i)=result%controls(j)
            result%controls(j)=temp
        end do
    end subroutine

    integer function locality(v,spec) result(mode)
        type(semantic_source), intent(in) :: v
        type(locality_spec), intent(in) :: spec
        integer :: t
        mode=0
        t=spec%keyword
        select case(selector(v,v%lo(t),v%hi(t)))
        case('local')
            mode=locality_local
        case('local_init')
            mode=locality_init
        case('shared')
            mode=locality_shared
        case('reduce')
            mode=locality_reduce
        end select
    end function

    subroutine iteration_names(idx,result,opening)
        class(semantic_index), intent(in) :: idx
        type(statement_effects), intent(inout) :: result
        integer, intent(in) :: opening
        type(concurrent_header) :: h
        integer :: i,j,k,p,t,a
        associate(v=>idx%context)
            do i=result%ncontrols+1,1,-1
                if (i>result%ncontrols) then
                    if (opening==0) cycle
                    p=opening
                else
                    if (result%controls(i)%kind/=concurrent_iteration) cycle
                    p=result%controls(i)%opening
                end if
                call read_concurrent(v,p,idx%scopes(p),h)
                if (.not.h%complete) cycle
                do j=1,result%nsubjects
                    associate(o=>result%subjects(j))
                        if (o%construct/=0.or.o%alias/=0) cycle
                        if (p==opening.and.o%role/=role_mask) cycle
                        if (o%root%declaration_token>v%stmt(p+1)) cycle
                        a=o%tokens%first
                        do k=1,size(h%controls)
                            t=h%controls(k)%name
                            if (.not.same_name(v%text,v%lo,v%hi,v%hash,t,a)) cycle
                            o%construct=p
                            o%locality=locality_index
                            o%local_token=t
                            exit
                        end do
                        if (o%construct/=0.or.p==opening) cycle
                        do k=1,size(h%locality)
                            if (h%locality(k)%names%first==0) cycle
                            do t=h%locality(k)%names%first,h%locality(k)%names%last,2
                                if (.not.same_name(v%text,v%lo,v%hi,v%hash,t,a)) cycle
                                o%construct=p
                                o%locality=locality(v,h%locality(k))
                                o%local_token=t
                                exit
                            end do
                            if (o%construct/=0) exit
                        end do
                    end associate
                end do
            end do
        end associate
    end subroutine

    ! The tree already distinguishes triplet operands, including omitted
    ! bounds. Leave omitted endpoints symbolic until shape evidence exists.
    subroutine add_subscript(v,tree,node,which,result,refs,facts)
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        type(reference_binding), intent(in) :: refs(:)
        type(type_fact), intent(in) :: facts(:)
        integer, intent(in) :: node,which
        type(statement_effects), intent(inout) :: result
        integer :: c,k,values(3),origin(3)
        logical :: known(3)
        origin=0
        associate(n=>tree%nodes)
            call result%select_part(which,n(node)%first,n(node)%last)
            select case(which)
            case(select_index)
                if (.not.endpoint(node,1)) return
                values(2)=values(1)
                values(3)=1
            case(select_range)
                known=[.false.,.false.,.true.]
                values(3)=1
                c=n(node)%child
                do while(c/=0)
                    k=n(c)%slot
                    if (k<1.or.k>3) return
                    known(k)=endpoint(c,k)
                    c=n(c)%next
                end do
                if (.not.all(known)) return
                if (origin(1)/=origin(2).or.origin(3)/=0) return
            case default
                return
            end select
            result%selections(result%nselections)%bounds=subscript_range(values(1),values(2),values(3))
            result%selections(result%nselections)%origin=origin(1)
        end associate
    contains
        ! Compare offsets only when the base is immutable. This also
        ! works for ASSOCIATE selectors evaluated in an earlier statement.
        logical function endpoint(j,axis) result(ok)
            integer, intent(in) :: j,axis
            integer :: a,b
            associate(n=>tree%nodes)
                ok=literal_bound(v,span(n(j)%first,n(j)%last),values(axis))
                if (ok.or.axis==3) return
                a=j
                values(axis)=0
                if (n(j)%kind==add.or.n(j)%kind==subtract) then
                    a=n(j)%child
                    b=n(a)%next
                    if (.not.literal_bound(v,span(n(b)%first,n(b)%last),values(axis))) return
                    if (n(j)%kind==subtract) values(axis)=-values(axis)
                end if
                if (n(a)%kind/=name_node.or.facts(a)%category/=whole.or.facts(a)%rank/=0) return
                if (iand(refs(a)%attributes,is_constant)==0) return
                origin(axis)=refs(a)%declaration_token
                ok=origin(axis)>0
            end associate
        end function
    end subroutine

    ! Infer at the opening, outside the alias's own visibility interval.
    ! An array selector freezes its subscripts there. Never re-evaluate
    ! them at a use, or reinterpret a subscript of the alias as one of
    ! the underlying object. Pointer selectors require entry-time flow.
    subroutine associate_root(idx,obj,result)
        class(semantic_index), intent(in) :: idx
        type(effect_subject), intent(inout) :: obj
        type(statement_effects), intent(inout) :: result
        type(expression_tree) :: tree
        type(type_fact), allocatable :: facts(:)
        type(reference_binding), allocatable :: ref(:)
        integer :: k,t,opening,root,c,which
        t=obj%alias
        do k=idx%aliases%count,1,-1
            if (idx%aliases%names(k)%token/=t) cycle
            opening=idx%aliases%names(k)%opening
            if (idx%scopes(opening)%kind/=stmt_associate.and.idx%scopes(opening)%kind/=stmt_select) return
            associate(tokens=>idx%aliases%sources(k))
                if (tokens%first==0) return
                call read_expression(idx%context,tokens,tree)
            end associate
            root=tree%root
            if (root==0) return
            if (tree%nodes(root)%kind/=name_node.and.tree%nodes(root)%kind/=reference_node) return
            if (allocated(ref)) deallocate(ref)
            allocate(ref(tree%count))
            call bind_references(idx%context,tree,idx%scopes,idx%scopes(opening)%scope,idx%names,ref, &
                                 aliases=idx%aliases%names(:idx%aliases%count),lookup=idx%lookup)
            call infer_types(idx%context,tree,idx%scopes,idx%scopes(opening)%scope,idx%names,facts, &
                             idx%aliases,idx%lookup,ref,access=.true.)
            if (tree%nodes(root)%kind==reference_node) then
                if (obj%selected.or.ref(root)%kind/=data_binding) return
                c=tree%nodes(root)%child
                if (tree%nodes(c)%kind/=name_node.or.facts(c)%associate_token/=0) return
                c=tree%nodes(c)%next
                do while(c/=0)
                    which=select_index
                    if (tree%nodes(c)%kind==triplet_node) then
                        which=select_range
                    else if (facts(c)%rank/=0) then
                        return
                    end if
                    call add_subscript(idx%context,tree,c,which,result,ref,facts)
                    c=tree%nodes(c)%next
                end do
                obj%selected=.true.
            end if
            t=facts(root)%associate_token
            if (t/=0) cycle
            if (iand(ref(root)%attributes,ior(is_pointer,is_constant))/=0) return
            if (ref(root)%declaration_token/=0.or.ref(root)%object_slot/=0) obj%root=ref(root)
            return
        end do
    end subroutine

    module procedure collect_effects
        integer :: current,shift,kind,k,i,role,guard,outer,depth,position,slot,subject,source,phase,association
        integer, allocatable :: mapping(:)
        type(reference_binding) :: callee
        type(assignment_check) :: assignment_result
        type(assignment_operands) :: operands
        integer :: opening,lhs,rhs,region,component_budget
        logical :: dispatch
        type(effect_subject) :: obj
        type(loop_control) :: loop
        type(control_header) :: header
        type(action_contract) :: action
        logical :: masked,outer_mask,conditional,has_source,optional_actual,async,sync_possible
        logical :: escape_mask,masked_ieee,unmasked_ieee
        if (.not.self%typed.or..not.self%trees) error stop 'statement_effects requires trees and types'
        result%statement=s
        result%count=0
        result%nsubjects=0
        result%nselections=0
        result%unit_number=-1
        result%transfer_id=0
        result%gaps=0
        call self%translate(s,current,shift)
        call storage_groups(self%context,self%scopes,self%names,work)
        call self%regions(s,work%regions,access=.true.)
        if (.not.work%regions%complete()) call gap(gap_syntax)
        kind=self%items(s)%kind
        if (self%items(s)%action/=0) kind=self%items(s)%action_kind
        call enclosing(self,current,result,work,outer,outer_mask)
        depth=result%ncontrols
        guard=outer
        masked=outer_mask
        if (self%items(s)%action/=0) then
            guard=current
            masked=masked.or.self%items(s)%kind==stmt_where_stmt
            select case(self%items(s)%kind)
            case(stmt_if_stmt)
                call result%add_control(current,current,condition_true)
            case(stmt_where_stmt)
                call result%add_control(current,current,mask_true)
            case default
                call gap(gap_control)
            end select
        end if
        role=0
        escape_mask=.false.
        position=0
        association=0
        optional_actual=.false.
        subject=0
        slot=0
        phase=phase_evaluate
        source=evidence_direct
        conditional=.false.
        has_source=.false.
        async=.false.
        sync_possible=.true.
        dispatch=.false.
        component_budget=512
        select case(kind)
        case(stmt_declaration,stmt_data)
            ! Static initialization is independent of enclosing runtime
            ! guards, including those surrounding a BLOCK declaration.
            result%ncontrols=0
            guard=0
            masked=.false.
            phase=phase_initial
            call initial_objects()
            call gap(gap_statement)
            return
        case(stmt_subroutine,stmt_function,stmt_block)
            if (self%scopes(self%scopes(current)%scope)%kind==stmt_interface) return
            call scope_events(current,phase_entry)
            ! Specification expressions and implicit locals are still open.
            call gap(gap_statement)
            return
        case(stmt_call,stmt_nullify,stmt_branch)
        case(stmt_return,stmt_end,stmt_exit,stmt_cycle)
            ! Other procedure termination effects are still open.
            if (kind==stmt_exit.or.kind==stmt_cycle) then
                call gap(gap_control)
                call construct_exit()
            else
                call gap(gap_statement)
                call procedure_exit()
            end if
            ! A single-line IF condition and an alternate return code
            ! still have ordinary expression effects.
            subject=0
            source=evidence_direct
            phase=phase_evaluate
        case(stmt_assignment)
            opening=self%assignment_interface(self%scopes(current)%scope)
            dispatch=opening/=0
            if (associated(self%lookup)) dispatch=dispatch.or.self%lookup%has_bound_assignments
            if (dispatch) then
                lhs=0
                rhs=0
                do k=1,work%regions%count
                    if (work%regions%items(k)%role==role_lhs) lhs=k
                    if (work%regions%items(k)%role==role_rhs) rhs=k
                end do
                dispatch=lhs/=0.and.rhs/=0
                if (dispatch.and.opening<0) call gap(gap_implicit)
                dispatch=dispatch.and.opening>=0
            end if
        case(stmt_if,stmt_where,stmt_associate)
            if (self%scopes(current)%closing==0) call gap(gap_control)
        case(stmt_do)
            loop=read_loop(self%context,self%scopes(current)%code,self%context%stmt(current+1))
            if (loop%concurrent/=0) call concurrent_events()
            if (.not.loop%complete.or.loop%label/=0.or.loop%concurrent/=0.or.self%scopes(current)%closing==0) &
                call gap(gap_control)
        case(stmt_select,stmt_guard)
            header=read_control(self%context,kind,self%scopes(current)%code,self%context%stmt(current+1))
            if (.not.header%complete.or.(header%rule/=1143.and.header%rule/=1144)) call gap(gap_control)
            ! CASE values are constant expressions, not runtime reads.
            if (kind==stmt_guard.and.header%rule==1144) return
        case(stmt_forall,stmt_forall_stmt)
            call gap(gap_control)
        case(stmt_end_construct)
            select case(self%scopes(self%scopes(current)%parent)%kind)
            case(stmt_block)
                call scope_events(self%scopes(current)%parent,phase_termination)
            case(stmt_if,stmt_where,stmt_select)
                return
            case(stmt_do)
                ! Ordinary loop control effects are owned by the header,
                ! including increments reached via CYCLE.
                associate(p=>self%scopes(current)%parent)
                    loop=read_loop(self%context,self%scopes(p)%code,self%context%stmt(p+1))
                    if (loop%complete.and.loop%label==0.and.loop%concurrent==0) return
                end associate
            end select
            if (work%regions%image_control/=0) call emit(effect_sync)
            call gap(gap_control)
        case(stmt_critical,stmt_change)
            if (work%regions%image_control/=0) call emit(effect_sync)
            call gap(gap_control)
        case(stmt_allocate,stmt_deallocate)
            do k=1,work%regions%count
                if (work%regions%items(k)%role==role_source) has_source=.true.
            end do
            call gap(gap_implicit)
        case(stmt_read:stmt_endfile)
            call emit(effect_io)
            if (kind==stmt_wait) call emit(effect_wait)
            do k=1,work%regions%count
                associate(reg=>work%regions%items(k))
                    if (reg%role==role_unit) then
                        if (literal_bound(self%context,span(reg%tokens%first+shift,reg%tokens%last+shift),i)) &
                            result%unit_number=max(-1,i)
                    else if (reg%role==role_id.or.reg%role==role_wait_id) then
                        result%transfer_id=-1
                    end if
                end associate
                if (work%regions%items(k)%role/=role_asynchronous) cycle
                if (kind/=stmt_read.and.kind/=stmt_write) cycle
                async=.true.
                associate(v=>self%context,b=>work%regions%items(k)%tokens)
                    if (b%first/=b%last) cycle
                    i=b%first+shift
                    select case(selector(v,v%lo(i),v%hi(i)))
                    case("'no'",'"no"')
                        async=.false.
                    case("'yes'",'"yes"')
                        sync_possible=.false.
                    end select
                end associate
            end do
            if (async) call emit(effect_pending,.true.)
            if (kind==stmt_read.or.kind==stmt_write) call namelist_transfer()
            call gap(gap_io)
        case(stmt_lock:stmt_notify_wait)
            call emit(effect_sync)
            call gap(gap_environment)
        case default
            call gap(gap_statement)
            return
        end select
        do k=1,work%regions%count
            ! Retain the RHS facts before processing destination events.
            ! Both operands then use the same trees as ordinary accesses.
            region=k
            if (dispatch) then
                if (k==min(lhs,rhs)) region=rhs
                if (k==max(lhs,rhs)) region=lhs
            end if
            associate(r=>work%regions%items(region))
                role=r%role
                if (role==role_argument) position=position+1
                if (role==role_callee) then
                    ! Get the CALL map once, without inferring the callee a second time.
                    callee=self%call_binding(s,mapping)
                    if (callee%kind/=procedure_binding.and.r%tokens%first==r%tokens%last) &
                        call builtin(r%tokens%first+shift)
                    if (allocated(mapping)) then
                        if (size(mapping)/=count(work%regions%items(:work%regions%count)%role==role_argument)) &
                            deallocate(mapping)
                    end if
                    if (.not.allocated(mapping).or.callee%argument_status==arguments_invalid) call gap(gap_interface)
                    if (.not.action%known) call gap(gap_body)
                    obj=effect_subject(root=callee,tokens=span(r%tokens%first+shift,r%tokens%last+shift), &
                                       token=r%tokens%first+shift,role=role)
                    call result%add_subject(obj)
                    subject=result%nsubjects
                    if (action%known) source=evidence_intrinsic
                    call emit(effect_invoke)
                    if (action%state/=0.and.allocated(mapping)) then
                        subject=0
                        call emit(action%state)
                        if (action%state==effect_sync.or.action%state==effect_command) call gap(gap_environment)
                        if (action%state==effect_transfer) call gap(gap_alias)
                    end if
                    source=evidence_direct
                    cycle
                end if
                call self%expression(s,r,work%tree,work%facts,work%refs,work%access,work%selectors,dummy_slots=work%slots)
            end associate
            if (work%tree%root==0) then
                call gap(gap_syntax)
                cycle
            end if
            if (dispatch) then
                call capture_operand(self%context,role,work%tree,work%facts,work%refs,operands)
                if (role==role_lhs) call defined_assignment()
            end if
            conditional=.false.
            if (masked) call evaluation_masks()
            masked_ieee=.false.
            unmasked_ieee=.false.
            do i=1,work%tree%count
                select case(work%tree%nodes(i)%kind)
                case(conditional_node,implied_do_node)
                    conditional=.true.
                    call gap(gap_control)
                case(defined_unary,defined_binary)
                    call gap(gap_body)
                case(add,subtract,multiply,divide,power)
                    if (work%facts(i)%category/=floating.and.work%facts(i)%category/=cmplx_type) cycle
                    if (masked) escape_mask=work%unmasked(i)
                    if (escape_mask) then
                        unmasked_ieee=.true.
                    else
                        masked_ieee=.true.
                    end if
                end select
            end do
            escape_mask=.false.
            if (masked_ieee.or.unmasked_ieee) then
                subject=0
                source=evidence_implicit
                if (masked_ieee) call emit(effect_ieee,.true.)
                if (unmasked_ieee) then
                    escape_mask=.true.
                    call emit(effect_ieee,.true.)
                    escape_mask=.false.
                end if
                call gap(gap_environment)
            end if
            do i=1,work%tree%count
                if (work%tree%nodes(i)%kind/=name_node) cycle
                if (work%access(i)==base.or.work%refs(i)%kind==complex_part_binding) cycle
                if (masked) escape_mask=work%unmasked(i)
                call occurrence(i)
                escape_mask=.false.
                optional_actual=.false.
            end do
            conditional=.false.
            phase=phase_evaluate
            source=evidence_direct
            slot=0
        end do
        if (association/=0) then
            if (result%events(association)%possible) then
                subject=result%events(association)%subject
                call emit(effect_disassociate,.true.)
                call emit(effect_invalidate,.true.)
            end if
        end if
        call iteration_names(self,result,merge(current,0,kind==stmt_do.and.loop%concurrent/=0))
    contains
        ! R805: an initial data/procedure target and a null initializer
        ! change association status, never the definition of the target.
        integer function pointer_initializer(scope,init) result(op)
            integer, intent(in) :: scope
            type(span), intent(in) :: init
            integer :: t
            op=0
            t=init%first+1
            if (t>init%last) return
            associate(v=>self%context)
                if (token_word(v,init%first,init%last)/='=>') return
                if (v%hash(t)==0) return
                if (token_word(v,t,init%last)=='null'.and.t<init%last) then
                    if (token_word(v,t+1,init%last)=='(') then
                        if (visible_intrinsic(v,self%scopes,scope,self%names,t,self%lookup)/=intrinsic_id('null')) return
                        op=effect_disassociate
                        return
                    end if
                end if
                op=effect_associate
            end associate
        end function

        subroutine initial_objects()
            type(statement_form) :: form
            type(type_fact) :: f
            integer :: scope,j,t,op
            scope=self%scopes(current)%scope
            if (self%scopes(scope)%kind==stmt_type) return
            if (kind==stmt_data) then
                call read_form(self%context,self%scopes,current,form)
                if (.not.form%complete) return
                do j=1,form%count
                    if (form%parts(j)%role/='data_object') cycle
                    t=form%parts(j)%tokens%first
                    ! A part or implied DO does not establish whole-object
                    ! definition. Pointer DATA needs value correspondence.
                    if (t/=form%parts(j)%tokens%last) cycle
                    if (.not.implicit_object(t,scope,f)) cycle
                    if (iand(obj%root%attributes,ior(is_pointer,is_constant))/=0) cycle
                    call result%add_subject(obj)
                    subject=result%nsubjects
                    call emit(effect_define)
                end do
                return
            end if
            if (.not.allocated(self%scopes(current)%decl)) return
            associate(d=>self%scopes(current)%decl)
                if (d%is_parameter) return
                do j=1,size(d%entities)
                    associate(init=>d%entities(j)%initialization)
                        if (init%first==0.or.init%last<=init%first) cycle
                        t=d%entities(j)%tokens%first
                        if (d%is_procedure) then
                            if (.not.d%is_pointer) cycle
                            obj=effect_subject(tokens=span(t,t),token=t,rank=0)
                            obj%root=reference_binding(kind=procedure_binding,declaration_token=t,attributes=is_pointer)
                        else
                            if (.not.implicit_object(t,scope,f)) cycle
                            if (iand(obj%root%attributes,is_constant)/=0) cycle
                        end if
                        op=effect_define
                        if (iand(obj%root%attributes,is_pointer)/=0) then
                            op=pointer_initializer(scope,init)
                            if (op==0) cycle
                        end if
                        call result%add_subject(obj)
                        subject=result%nsubjects
                        call emit(op)
                    end associate
                end do
            end associate
        end subroutine

        subroutine construct_exit()
            type(construct_link) :: link
            integer :: p
            call read_link(self%context,self%scopes,current,link)
            if (.not.link%matches.or.link%target==0) return
            p=self%scopes(current)%parent
            do while(p>0)
                if (self%scopes(p)%kind==stmt_block) call scope_events(p,phase_termination)
                if (p==link%target) exit
                p=self%scopes(p)%parent
            end do
        end subroutine

        subroutine defined_assignment()
            integer :: t
            if (opening==0) then
                if (operands%lhs%fact%category/=derived) return
            end if
            assignment_result=assess_assignment(self,current,opening,operands)
            if (assignment_result%specific%kind/=procedure_binding) then
                if (assignment_result%reason==assignment_dispatch) call gap(gap_implicit)
                return
            end if
            ! A linked provider's name token belongs to a different view.
            t=work%regions%items(lhs)%tokens%last+shift+1
            if (.not.associated(self%lookup)) t=self%scopes(assignment_result%specific%local_subroutine)%name
            call result%add_subject(effect_subject(root=assignment_result%specific,tokens=span(t,t),token=t,role=role_callee))
            subject=result%nsubjects
            source=evidence_implicit
            call emit(effect_invoke,assignment_result%status/=assignment_valid)
            call gap(gap_body)
            source=evidence_direct
        end subroutine

        ! Implicit subjects originate at declarations, possibly outside
        ! the primary file. Resolve them in the declaring scope.
        logical function implicit_object(t,scope,f) result(ok)
            integer, intent(in) :: t,scope
            type(type_fact), intent(out) :: f
            type(entity_ref) :: ref,def
            type(declaration_facts) :: info
            integer :: name
            ok=.false.
            associate(v=>self%context)
                ref=self%names%find(v%text,v%lo,v%hi,v%hash,t,scope,.true.)
                if (ref%statement==0.or.ref%entity<=0.or.ref%callable) return
                info=facts_for(v,self%scopes,ref,self%names)
                f%rank=info%rank
                f%category=info%spec%category
                name=info%spec%type_name
                if (name>0) then
                    def=self%names%find(v%text,v%lo,v%hi,v%hash,name,ref%scope,.true.,derived=.true.)
                    f%definition=def%statement
                end if
                obj=effect_subject(tokens=span(t,t),token=t,rank=f%rank,role=role)
                obj%root=reference_binding(kind=data_binding,declaration_token=ref%name,attributes=info%attributes)
                call locate_storage(work,result,obj)
                if (obj%storage_group/=0.or.iand(info%attributes,is_pointer)/=0) call gap(gap_alias)
                ok=.true.
            end associate
        end function

        subroutine procedure_exit()
            integer :: p
            p=self%scopes(current)%scope
            do while(self%scopes(p)%kind==stmt_block)
                call scope_events(p,phase_termination)
                p=self%scopes(p)%scope
            end do
            if (.not.any(self%scopes(p)%kind==[stmt_function,stmt_subroutine,stmt_procedure])) return
            if (self%scopes(self%scopes(p)%scope)%kind==stmt_interface) return
            call scope_events(p,phase_termination)
        end subroutine

        ! 7.5.6.3, 9.7.3.2 and 19.6.6(3,23). Use the declaring
        ! scope even when an inner BLOCK shadows the local on RETURN.
        subroutine scope_events(opening,when)
            integer, intent(in) :: opening,when
            integer :: j,t
            logical :: alloc,ptr
            type(procedure_interface), pointer :: sig
            type(type_fact) :: f
            sig=>self%names%signature(opening)
            call work%lifetimes%collect(self%context,self%scopes,self%names,opening,sig)
            source=evidence_implicit
            phase=when
            associate(range=>work%lifetimes%scopes(opening))
                if (range%storage) call gap(gap_alias)
                if (range%incomplete) call gap(gap_implicit)
                do j=range%first,range%last
                    associate(local=>work%lifetimes%locals(j))
                        ptr=iand(local%attributes,is_pointer)/=0
                        alloc=iand(local%attributes,is_allocatable)/=0
                        if (when==phase_entry) then
                            if (ptr.or.alloc.or.(local%category/=derived.and..not.local%automatic_empty)) cycle
                        else
                            if (local%out_dummy.or.local%automatic_empty) cycle
                        end if
                        t=local%token
                        obj=effect_subject(tokens=span(t,t),token=t,rank=local%rank)
                        obj%root=reference_binding(kind=data_binding,declaration_token=t,attributes=local%attributes)
                        if (iand(local%attributes,is_procedure)/=0) obj%root%kind=procedure_binding
                        call locate_storage(work,result,obj)
                        if (ptr.or.obj%storage_group/=0) call gap(gap_alias)
                        call result%add_subject(obj)
                        subject=result%nsubjects
                        if (ptr) then
                            call emit(effect_invalidate,local%possible)
                            cycle
                        end if
                        if (local%automatic_empty) then
                            call emit(effect_define,local%possible)
                            cycle
                        end if
                        if (local%category==derived) then
                            f=type_fact(derived,local%rank,definition=local%definition)
                            conditional=local%possible
                            call derived_events(f,0)
                            conditional=.false.
                        end if
                        if (when==phase_entry) cycle
                        if (alloc) then
                            call emit(effect_deallocate,.true.)
                            if (local%coarray) then
                                call emit(effect_sync,.true.)
                                call gap(gap_environment)
                            end if
                        end if
                        call emit(effect_undefine,local%possible.or.alloc)
                    end associate
                end do
            end associate
            subject=0
            source=evidence_direct
            phase=phase_evaluate
        end subroutine

        ! Explicit list items and implicit namelist members follow the
        ! same input phases. SIZE= shares asynchronous completion but
        ! also supplies a count at end of record.
        subroutine input_events()
            if (async) then
                call emit(effect_undefine,.true.)
                phase=phase_completion
                call emit(effect_define,.true.)
            end if
            if (sync_possible) then
                phase=phase_success
                call emit(effect_define,role/=role_size)
                if (role==role_size) then
                    phase=phase_eor
                    call emit(effect_define)
                end if
            end if
            if (role==role_size) return
            phase=phase_error
            call emit(effect_undefine)
            phase=phase_eof
            call emit(effect_undefine)
        end subroutine

        subroutine namelist_transfer()
            type(io_statement) :: io
            type(io_control) :: control
            type(statement_form) :: form
            type(type_fact) :: f
            integer :: start,group,scope,j,l,t,first,last
            logical :: active,found
            associate(v=>self%context)
                start=self%scopes(current)%code
                if (self%scopes(current)%action/=0) start=self%scopes(current)%action
                io=read_io(v,kind,start,v%stmt(current+1))
                group=0
                do while(io%next(v,control))
                    if (control%value%first/=control%value%last) cycle
                    t=control%tokens%first
                    if (control%role/=role_format.and.selector(v,v%lo(t),v%hi(t))/='nml') cycle
                    if (v%hash(control%value%first)/=0) group=control%value%first
                end do
                if (group==0) return
                scope=self%scopes(current)%scope
                source=evidence_implicit
                role=merge(role_input,role_output,kind==stmt_read)
                found=.false.
                do while(scope>0)
                    first=scope+1
                    if (scope>=size(v%stmt)) first=1 ! implicit main program
                    last=current-1
                    if (self%scopes(scope)%closing>0) last=min(last,self%scopes(scope)%closing-1)
                    do j=first,last
                        if (self%scopes(j)%scope/=scope.or.self%scopes(j)%kind/=stmt_namelist) cycle
                        call read_form(v,self%scopes,j,form)
                        if (.not.form%complete) cycle
                        active=.false.
                        do l=1,form%count
                            t=form%parts(l)%tokens%first
                            if (form%parts(l)%rule/=872) then
                                active=same_name(v%text,v%lo,v%hi,v%hash,t,group)
                                found=found.or.active
                                cycle
                            end if
                            if (.not.active) cycle
                            if (.not.implicit_object(t,scope,f)) then
                                call gap(gap_identity)
                                cycle
                            end if
                            call result%add_subject(obj)
                            subject=result%nsubjects
                            phase=phase_evaluate
                            if (kind==stmt_write) then
                                call emit(effect_read,.true.)
                            else
                                call input_events()
                            end if
                        end do
                    end do
                    if (found) exit
                    scope=self%scopes(scope)%scope
                end do
                source=evidence_direct
                phase=phase_evaluate
                role=0
            end associate
        end subroutine

        subroutine builtin(t)
            integer, intent(in) :: t
            integer :: scope,key
            character(63) :: name
            associate(v=>self%context)
                scope=self%scopes(current)%scope
                name=selector(v,v%lo(t),v%hi(t))
                key=intrinsic_id(name)
                if (key==0) return
                if (.not.self%names%allows_intrinsic(v,self%scopes,t,scope,associated(self%lookup))) return
                if (associated(self%lookup)) then
                    if (.not.self%lookup%allows_intrinsic(v,scope,trim(name))) return
                end if
                action=intrinsic_contract(key)
                if (.not.action%known) return
                callee%kind=intrinsic_binding
                call map_action(action,v,t,v%stmt(current+1),mapping)
            end associate
        end subroutine

        subroutine builtin_actual(path)
            integer, intent(in) :: path
            source=evidence_intrinsic
            select case(action%mode(slot))
            case(input)
                call emit(effect_read)
            case(output)
                if (action%state==effect_sync) phase=phase_success
                call emit(effect_define,action%state==effect_command.or.action%state==effect_environment)
            case(status)
                call emit(effect_define)
            case(message)
                phase=phase_error
                call emit(effect_define,.true.)
            case(partial_update,update_value)
                call emit(effect_read,.true.)
                if (action%mode(slot)==partial_update) result%subjects(subject)%selected=.true.
                call emit(effect_define,.true.)
                if (action%state==effect_sync) call emit(effect_undefine,.true.)
            case(move_from)
                phase=phase_success
                call emit(effect_transfer)
                call emit(effect_undefine,.true.)
            case(move_to)
                phase=phase_success
                if (work%facts(path)%category==derived) call finalize(work%facts(path))
                call emit(effect_deallocate,.true.)
                call emit(effect_transfer)
                call emit(effect_define,.true.)
                call emit(effect_undefine,.true.)
            case(callback)
                call emit(effect_invoke,.true.)
                call gap(gap_body)
            end select
        end subroutine

        subroutine concurrent_events()
            type(concurrent_header) :: h
            type(expression_region) :: region
            integer :: j,t,mode
            call read_concurrent(self%context,current,self%scopes(current),h)
            if (.not.h%complete) return
            source=evidence_implicit
            phase=phase_iteration
            do j=1,size(h%controls)
                t=h%controls(j)%name
                obj=effect_subject(tokens=span(t,t),token=t,role=role_new_index,locality=locality_index, &
                                   local_token=t,construct=current,rank=0)
                call result%add_subject(obj)
                subject=result%nsubjects
                call emit(effect_define)
            end do
            do j=1,size(h%locality)
                mode=locality(self%context,h%locality(j))
                if (mode==0.or.mode==locality_shared) cycle
                do t=h%locality(j)%names%first,h%locality(j)%names%last,2
                    if (t==0) cycle
                    region=expression_region(tokens=span(t-shift,t-shift),role=role_association)
                    call self%expression(s,region,work%tree,work%facts,work%refs,resolve_data=.true.)
                    if (work%tree%root==0) then
                        call gap(gap_identity)
                        cycle
                    end if
                    obj=effect_subject(root=work%refs(work%tree%root),tokens=span(t,t),token=t,role=role_association)
                    if (obj%root%declaration_token==0.and.obj%root%object_slot==0) call gap(gap_identity)
                    if (mode==locality_init.or.mode==locality_reduce) then
                        call result%add_subject(obj)
                        subject=result%nsubjects
                        phase=merge(phase_iteration,phase_termination,mode==locality_init)
                        call emit(effect_read,.true.)
                        if (mode==locality_reduce) call emit(effect_define,.true.)
                    end if
                    obj%construct=current
                    obj%local_token=t
                    obj%locality=mode
                    call result%add_subject(obj)
                    subject=result%nsubjects
                    phase=phase_iteration
                    if (mode/=locality_local) call emit(effect_define,.true.)
                    phase=phase_iteration_end
                    if (mode/=locality_reduce) call emit(effect_undefine)
                end do
            end do
            phase=phase_evaluate
            source=evidence_direct
            subject=0
        end subroutine

        subroutine gap(flag)
            integer, intent(in) :: flag
            result%gaps=ior(result%gaps,flag)
        end subroutine

        ! Retain candidate FINAL procedures as implicit calls. Local type
        ! bodies provide concrete names and often ranks; dynamic types,
        ! component lifetimes and finalization order still require a gap.
        subroutine finalize(f)
            type(type_fact), intent(in) :: f
            call derived_events(f)
        end subroutine

        recursive subroutine derived_events(f,level)
            type(type_fact), intent(in) :: f
            integer, optional, intent(in) :: level
            type(statement_form) :: form
            type(reference_binding) :: binding
            type(procedure_interface), pointer :: sig
            type(entity_ref) :: parent_type
            integer :: def,j,l,t,scope,saved,previous_source
            saved=subject
            previous_source=source
            source=evidence_implicit
            if (.not.present(level).or.phase/=phase_entry) call emit(effect_finalize,.true.)
            call gap(gap_implicit)
            def=f%definition
            do while(def>0.and.def<=ubound(self%scopes,1))
                scope=self%scopes(def)%scope
                do j=def+1,self%scopes(def)%closing-1
                    if (present(level).and.phase==phase_entry) exit
                    if (self%scopes(j)%scope/=def.or.self%scopes(j)%kind/=stmt_final) cycle
                    call read_form(self%context,self%scopes,j,form)
                    if (.not.form%complete) cycle
                    do l=1,form%count
                        t=form%parts(l)%tokens%first
                        binding=reference_binding(kind=procedure_binding)
                        if (associated(self%lookup)) then
                            binding%project_subroutine=self%lookup%specific_procedure(self%context,scope,t,stmt_subroutine)
                        else
                            binding%local_subroutine=self%names%local_specific(self%context,self%scopes,t,scope,stmt_subroutine)
                        end if
                        sig=>self%signature(binding)
                        if (associated(sig)) then
                            if (allocated(sig%dummy)) then
                                if (size(sig%dummy)/=1) cycle
                                if (.not.sig%elemental.and.sig%dummy(1)%declared%rank>=0.and.f%rank>=0.and. &
                                    sig%dummy(1)%declared%rank/=f%rank) cycle
                            end if
                        end if
                        call result%add_subject(effect_subject(root=binding,tokens=span(t,t),token=t,role=role_callee))
                        subject=result%nsubjects
                        call emit(effect_invoke,.true.)
                        call gap(gap_body)
                    end do
                end do
                if (present(level)) call component_events(def,saved,level)
                ! The parent component also undergoes finalization.
                ! An extensible parent must already have been defined;
                ! decreasing openings bound even malformed ancestry.
                call read_form(self%context,self%scopes,def,form)
                if (.not.form%complete) exit
                parent_type=entity_ref()
                do l=1,form%count
                    if (form%parts(l)%rule/=728.or.form%parts(l)%value%first==0) cycle
                    t=form%parts(l)%tokens%first
                    associate(v=>self%context)
                        if (attribute_kind(selector(v,v%lo(t),v%hi(t)))/=attr_extends) cycle
                        t=form%parts(l)%value%first
                        parent_type=self%names%find(v%text,v%lo,v%hi,v%hash,t,scope,.true.,derived=.true.)
                    end associate
                    exit
                end do
                if (parent_type%statement>=def) exit
                def=parent_type%statement
            end do
            subject=saved
            source=previous_source
        end subroutine

        ! At scope boundaries describe component paths relative to the local
        ! object, never as independent variables of the type definition.
        ! One path represents the components of all array elements.
        recursive subroutine component_events(def,parent,level)
            integer, intent(in) :: def,parent,level
            type(effect_subject) :: part
            type(entity_ref) :: ref,definition
            type(declaration_facts) :: info
            type(type_fact) :: f
            integer :: j,l,t,h,saved,init,op
            logical :: alloc
            if (level>=16.or.component_budget<=0) then
                call gap(gap_implicit)
                return
            end if
            saved=subject
            do j=def+1,self%scopes(def)%closing-1
                if (self%scopes(j)%scope/=def.or.self%scopes(j)%kind/=stmt_declaration) cycle
                if (.not.allocated(self%scopes(j)%decl)) cycle
                associate(d=>self%scopes(j)%decl,v=>self%context)
                    if (d%is_parameter) cycle
                    if (phase/=phase_entry.and.(d%is_procedure.or.d%is_pointer)) cycle
                    do l=1,size(d%entities)
                        ref=declared_entity(self%scopes,j,l)
                        info=facts_for(v,self%scopes,ref,self%names)
                        alloc=iand(info%attributes,is_allocatable)/=0
                        op=0
                        if (phase==phase_entry) then
                            if (alloc) cycle
                            init=d%entities(l)%initialization%first
                            if (d%is_pointer) then
                                if (init==0) cycle
                                op=pointer_initializer(self%scopes(def)%scope,d%entities(l)%initialization)
                                if (op==0) cycle
                            else if (init/=0) then
                                op=effect_define
                            else if (info%spec%category/=derived) then
                                cycle
                            end if
                        else if (.not.alloc.and.info%spec%category/=derived) then
                            cycle
                        end if
                        if (component_budget<=0) then
                            call gap(gap_implicit)
                            subject=saved
                            return
                        end if
                        component_budget=component_budget-1
                        part=result%subjects(parent)
                        part%selected=.true.
                        part%rank=info%rank
                        part%storage_offset=-1
                        part%storage_units=-1
                        do h=part%first,part%last
                            t=result%selections(h)%tokens%first
                            call result%select_part(select_component,t,t)
                        end do
                        part%first=result%nselections-(part%last-part%first)
                        call result%select_part(select_component,ref%name,ref%name)
                        part%last=result%nselections
                        call result%add_subject(part)
                        subject=result%nsubjects
                        if (op/=0) then
                            call emit(op)
                            cycle
                        end if
                        if (info%spec%category==derived) then
                            t=info%spec%type_name
                            if (t<=0) then
                                call gap(gap_implicit)
                                if (alloc) call emit(effect_deallocate,.true.)
                                cycle
                            end if
                            definition=self%names%find(v%text,v%lo,v%hi,v%hash,t,def,.true.,derived=.true.)
                            f=type_fact(derived,info%rank)
                            f%definition=definition%statement
                            if (f%definition==def) then
                                if (phase/=phase_entry) call emit(effect_finalize,.true.)
                                call gap(gap_implicit)
                            else
                                call derived_events(f,level+1)
                            end if
                        end if
                        if (alloc) call emit(effect_deallocate,.true.)
                    end do
                end associate
            end do
            subject=saved
        end subroutine

        ! 10.2.3.2(9-11): evaluate a constructor or nonelemental call
        ! and its entire subtree outside WHERE. Its parent still consumes
        ! the result under the original mask. Walk only masked regions.
        subroutine evaluation_masks()
            type(procedure_interface), pointer :: sig
            integer :: id,p,key
            logical :: known
            associate(tree=>work%tree,n=>work%tree%nodes)
                if (allocated(work%unmasked)) then
                    if (size(work%unmasked)<tree%count) deallocate(work%unmasked)
                end if
                if (.not.allocated(work%unmasked)) allocate(work%unmasked(size(n)))
                id=tree%root
                do
                    p=n(id)%parent
                    work%unmasked(id)=.false.
                    if (p/=0) work%unmasked(id)=work%unmasked(p)
                    if (.not.work%unmasked(id)) then
                        select case(n(id)%kind)
                        case(array_node)
                            work%unmasked(id)=.true.
                        case(reference_node)
                            known=.true.
                            associate(b=>work%refs(id))
                                select case(b%kind)
                                case(data_binding)
                                case(intrinsic_binding)
                                    key=catalog_key(id)
                                    known=key/=0
                                    if (known) known=procedures(key)%rule/=no_rule
                                    if (known) work%unmasked(id)=.not.elemental_function(procedures(key))
                                case(procedure_binding)
                                    sig=>self%signature(b)
                                    known=associated(sig)
                                    if (known) work%unmasked(id)=.not.sig%elemental
                                case default
                                    known=.false.
                                end select
                            end associate
                            if (.not.known) call gap(gap_control)
                        case(defined_unary,defined_binary)
                            call gap(gap_control)
                        end select
                    end if
                    if (n(id)%child/=0) then
                        id=n(id)%child
                        cycle
                    end if
                    do while(n(id)%next==0)
                        id=n(id)%parent
                        if (id==0) return
                    end do
                    id=n(id)%next
                end do
            end associate
        end subroutine

        subroutine emit(op,possible)
            integer, intent(in) :: op
            logical, optional, intent(in) :: possible
            type(effect_event) :: event
            event=effect_event(op,subject,phase,source,slot,guard,conditional.or.optional_actual,masked)
            if (present(possible)) event%possible=event%possible.or.possible
            event%depth=result%ncontrols
            if (role==role_condition.or.role==role_mask) then
                event%guard=outer
                event%masked=outer_mask
                event%depth=depth
            end if
            if (escape_mask.and.event%masked) then
                do while(event%depth>0)
                    select case(result%controls(event%depth)%kind)
                    case(mask_true,mask_false)
                        event%depth=event%depth-1
                    case default
                        exit
                    end select
                end do
                event%masked=.false.
                event%guard=0
                if (event%depth>0) event%guard=result%controls(event%depth)%statement
            end if
            call result%append(event)
        end subroutine

        subroutine occurrence(id)
            integer, intent(in) :: id
            integer :: part,path,root,p,mode,category,key,op
            logical :: ptr,alloc,complex_object
            phase=phase_evaluate
            source=evidence_direct
            slot=0
            associate(tree=>work%tree,n=>work%tree%nodes,b=>work%refs)
                mode=work%access(id)
                part=tree%binding_part(id)
                path=part
                do
                    p=n(path)%parent
                    if (p==0) exit
                    if (n(p)%kind/=component_node.and.n(p)%kind/=coindexed_node) exit
                    if (n(p)%kind==coindexed_node.and.n(p)%child/=path) exit
                    path=p
                end do
                root=path
                do while(n(root)%kind==component_node.or.n(root)%kind==coindexed_node)
                    root=n(root)%child
                end do
                obj=effect_subject(root=b(root),tokens=span(n(path)%first,n(path)%last),token=n(id)%token, &
                    role=role,image=image_token(tree,id), &
                    selected=n(path)%kind/=name_node,selector=work%selectors(id))
                if (n(root)%kind==reference_node) then
                    obj%alias=work%facts(n(root)%child)%associate_token
                else
                    obj%alias=work%facts(root)%associate_token
                end if
                obj%rank=work%facts(path)%rank
                obj%first=result%nselections+1
                if (obj%alias/=0) then
                    obj%root=reference_binding()
                    call associate_root(self,obj,result)
                    if (obj%root%declaration_token==0.and.obj%root%object_slot==0) call gap(gap_alias)
                end if
                ptr=iand(b(part)%attributes,is_pointer)/=0
                alloc=iand(b(part)%attributes,is_allocatable)/=0
                if (mode/=call_site) call selections(path,root)
                obj%last=result%nselections
                call locate_storage(work,result,obj)
                if (obj%storage_group/=0) call gap(gap_alias)
                if ((role==role_id.or.role==role_wait_id).and.tree%count==1.and..not.obj%indirect.and. &
                    obj%storage_group==0.and.obj%root%declaration_token>0) result%transfer_id=obj%root%declaration_token
                if (obj%indirect.or.obj%image/=0) call gap(gap_alias)
                if (mode/=call_site.and.obj%root%declaration_token==0.and.obj%root%object_slot==0) call gap(gap_identity)
                call result%add_subject(obj)
                subject=result%nsubjects
                category=work%facts(path)%category
                complex_object=category==derived.or.category==unknown
                if (complex_object.and.mode/=call_site) call gap(gap_implicit)
                select case(mode)
                case(read_value)
                    call emit(effect_read)
                case(write_value)
                    select case(role)
                    case(role_nullify)
                        call emit(effect_disassociate)
                    case(role_lhs)
                        if (assignment_result%specific%kind==procedure_binding) then
                            slot=1
                            call dummy_effects(assignment_result%specific,path)
                            return
                        end if
                        if (alloc.and.part==id) then
                            source=evidence_implicit
                            call emit(effect_deallocate,.true.)
                            call emit(effect_undefine,.true.)
                            call emit(effect_allocate,.true.)
                            source=evidence_direct
                        end if
                        if (category==derived) call finalize(work%facts(path))
                        call emit(effect_define,complex_object)
                        if (obj%storage_group/=0.and.obj%rank==0) call overlay(obj%root%declaration_token,category)
                    case(role_loop_variable)
                        call emit(effect_define)
                        if (kind==stmt_do.and.loop%variable/=0) then
                            phase=phase_iteration
                            source=evidence_implicit
                            call emit(effect_read)
                            call emit(effect_define)
                        end if
                    case(role_input,role_size)
                        call input_events()
                    case(role_iolength)
                        call emit(effect_define)
                    case(role_inquiry_result)
                        phase=phase_success
                        call emit(effect_define,.true.)
                        call emit(effect_undefine,.true.)
                        phase=phase_error
                        call emit(effect_undefine)
                    case(role_errmsg,role_iomsg)
                        phase=phase_error
                        call emit(effect_define)
                        if (role==role_iomsg.and.(kind==stmt_read.or.kind==stmt_wait)) then
                            phase=phase_eof
                            call emit(effect_define)
                            phase=phase_eor
                            call emit(effect_define)
                        end if
                    case(role_id,role_newunit)
                        phase=phase_success
                        call emit(effect_define)
                        if (role==role_id) then
                            phase=phase_error
                            call emit(effect_undefine)
                        end if
                    case(role_iostat,role_stat)
                        call emit(effect_define)
                    case default
                        call emit(effect_define,.true.)
                        call gap(gap_implicit)
                    end select
                case(pointer_access)
                    call emit(effect_associate,.true.)
                    association=result%count
                    call gap(gap_alias)
                case(target_access)
                    call emit(effect_target)
                    if (association/=0.and..not.ptr.and..not.complex_object) &
                        result%events(association)%possible=conditional
                case(allocate_object,deallocate_object)
                    phase=phase_success
                    if (mode==allocate_object) then
                        call emit(effect_allocate)
                        if (ptr) call emit(effect_associate)
                        if (has_source) call emit(effect_define,complex_object)
                        ! 19.6.6(12–13): default initialization, undefined
                        ! source parts and empty allocations affect status.
                        if (.not.has_source.or.complex_object) call emit(effect_undefine,.true.)
                    else
                        if (category==derived) call finalize(work%facts(path))
                        call emit(effect_deallocate)
                        if (alloc) call emit(effect_undefine)
                        if (ptr) call emit(effect_disassociate)
                    end if
                case(call_site)
                    optional_actual=optional_operand(part)
                    if (optional_actual) call gap(gap_control)
                    if (b(part)%kind==intrinsic_binding) source=evidence_intrinsic
                    call emit(effect_invoke)
                    if (b(part)%kind==intrinsic_binding) then
                        key=catalog_key(part)
                        if (key/=0.and.role==role_target.and.part==tree%root.and.association/=0) then
                            ! NULL is the catalog's contextual result. A null
                            ! pointer RHS disassociates even without MOLD.
                            if (procedures(key)%rule==contextual) then
                                result%events(association)%operation=effect_disassociate
                                result%events(association)%possible=.false.
                                association=0
                            end if
                        end if
                        op=intrinsic_use(part,key)
                        if (op==0) call gap(gap_intrinsic)
                        if (key/=0) then
                            if (op==effect_read.and.(category==floating.or.category==cmplx_type.or. &
                                procedures(key)%rule==ieee_predicate)) then
                                subject=0
                                call emit(effect_ieee,.true.)
                                call gap(gap_environment)
                            end if
                        end if
                    else
                        call gap(gap_body)
                    end if
                    if (b(part)%argument_status==arguments_invalid) call gap(gap_interface)
                case(actual)
                    call argument(path)
                case(uncertain)
                    if (role==role_unit.and.category==string_type.and.kind==stmt_write) then
                        phase=phase_success
                        call emit(effect_define,.true.)
                        phase=phase_error
                        call emit(effect_undefine,.true.)
                    else if (role==role_unit.and..not.complex_object) then
                        call emit(effect_read)
                    else
                        call gap(gap_identity)
                    end if
                case(update)
                    call emit(effect_sync)
                case default
                    if (role==role_association) then
                        call emit(effect_target)
                        if (obj%selected.or.ptr) call gap(gap_alias)
                    else
                        call gap(gap_statement)
                    end if
                end select
            end associate
        end subroutine

        ! 19.6.5(12-13), 19.6.6(1). Only project scalar definitions
        ! onto known storage intervals. Do not expand whole arrays.
        subroutine overlay(token,category)
            integer, value :: token,category
            integer :: saved,j,group,declaring,first,last,offset,op,g
            type(type_fact) :: f
            type(entity_ref) :: ref
            if (obj%storage_offset<0.or.obj%storage_units<=0) return
            if (category==derived.or.category==unknown) return
            saved=subject
            first=obj%storage_offset
            last=first+obj%storage_units
            group=obj%storage_sequence
            g=work%groups(token)
            associate(v=>self%context)
                ref=self%names%find(v%text,v%lo,v%hi,v%hash,token,self%scopes(current)%scope,.true.)
                if (ref%name/=token.or.ref%statement==0) return
                declaring=ref%scope
                do j=1,size(work%layouts(g)%objects)
                    associate(e=>work%layouts(g)%objects(j))
                        if (e%group/=group.or.e%token==token.or.e%width<=0.or.e%info%offset<0) cycle
                        if (e%category==derived) cycle
                        if (first>=e%info%offset+e%info%units.or.last<=e%info%offset) cycle
                        offset=max(0,first-e%info%offset)
                        offset=offset-mod(offset,e%width)
                        do while(offset<e%info%units.and.offset+e%info%offset<last)
                            op=0
                            if (first==e%info%offset+offset.and.last-first==e%width) then
                                op=merge(effect_define,effect_undefine,category==e%category)
                            else if (category==floating.and.last-first==2) then
                                op=effect_undefine
                            else if (category==cmplx_type.and.e%category==floating.and.e%width==1) then
                                op=effect_define
                            end if
                            if (op/=0) then
                                if (.not.implicit_object(e%token,declaring,f)) exit
                                call select_element(v,e,offset,result,obj)
                                call result%add_subject(obj)
                                subject=result%nsubjects
                                source=evidence_implicit
                                call emit(op)
                            end if
                            offset=offset+e%width
                            if (category==string_type) exit
                        end do
                    end associate
                end do
            end associate
            subject=saved
            source=evidence_direct
        end subroutine

        ! Follow only the designator spine. A name in a bound or a
        ! vector subscript receives its own subject in occurrence().
        recursive subroutine selections(node,root)
            integer, intent(in) :: node,root
            integer :: c,t,which
            associate(n=>work%tree%nodes)
                c=n(node)%child
                select case(n(node)%kind)
                case(component_node)
                    do while(c/=0)
                        call selections(c,root)
                        c=n(c)%next
                    end do
                case(coindexed_node)
                    call selections(c,root)
                    call result%select_part(select_image,n(node)%token,n(node)%last)
                case(name_node,reference_node)
                    t=n(node)%first
                    if (node/=root) call result%select_part(select_component,t,t)
                    if (iand(work%refs(node)%attributes,is_pointer)/=0) then
                        obj%indirect=.true.
                        call result%select_part(select_indirect,t,t)
                    end if
                    if (n(node)%kind==name_node) return
                    c=n(c)%next
                    do while(c/=0)
                        which=select_unknown
                        if (work%facts(c)%rank==0) which=select_index
                        if (work%facts(c)%rank==1) which=select_vector
                        if (n(c)%kind==triplet_node) which=select_range
                        call add_subscript(self%context,work%tree,c,which,result,work%refs,work%facts)
                        c=n(c)%next
                    end do
                case default
                    call gap(gap_identity)
                end select
            end associate
        end subroutine

        integer function catalog_key(ref) result(key)
            integer, intent(in) :: ref
            integer :: t
            t=work%tree%nodes(work%tree%nodes(ref)%child)%token
            key=visible_intrinsic(self%context,self%scopes,self%scopes(current)%scope,self%names,t,self%lookup)
        end function

        integer function intrinsic_use(ref,key,arg) result(op)
            integer, intent(in) :: ref,key
            integer, optional, intent(in) :: arg
            type(argument_map) :: args
            op=0
            if (key==0) return
            if (procedures(key)%rule==no_rule) return
            select case(procedures(key)%check)
            case(kind_check,huge_check)
                op=effect_type
            case(length_check)
                op=effect_length
            case(size_check,shape_check,lbound_check,ubound_check,rank_check)
                op=effect_shape
            case(present_check)
                op=effect_presence
            case(allocated_check)
                op=effect_allocation
            case(associated_check)
                op=effect_association
            case(no_check)
                ! NULL(MOLD=) borrows characteristics. Image inquiries
                ! need team and image state beyond the ordinary arguments.
                if (procedures(key)%rule==contextual) op=effect_type
            case default
                op=effect_read
            end select
            if (.not.present(arg).or.op==0) return
            if (op==effect_read) then
                select case(procedures(key)%rule)
                case(numeric_reduction,logical_reduction,ordered_reduction,count_reduction,reshape_result)
                    optional_actual=.true.
                end select
                return
            end if
            call match_arguments(forms(procedures(key)%form),self%context,work%tree, &
                                 work%tree%nodes(ref)%child,args,work%facts)
            if (args%status/=matched) then
                op=0
            else if (args%value(1)/=arg) then
                if (op==effect_association) then
                    op=effect_target
                else
                    op=effect_read
                end if
            end if
        end function

        subroutine argument(path)
            integer, intent(in) :: path
            type(procedure_interface), pointer :: sig
            type(reference_binding) :: binding
            integer :: a,p,op
            a=path
            p=work%tree%nodes(a)%parent
            if (p/=0) then
                if (work%tree%nodes(p)%kind==keyword_node) then
                    a=p
                    p=work%tree%nodes(a)%parent
                end if
            end if
            if (p==0) then
                binding=callee
                if (allocated(mapping).and.position>0) then
                    if (position<=size(mapping)) slot=mapping(position)
                end if
            else
                binding=work%refs(p)
                optional_actual=optional_operand(p)
                if (binding%kind==intrinsic_binding) then
                    source=evidence_intrinsic
                    op=intrinsic_use(p,catalog_key(p),path)
                    if (op==0) then
                        call gap(gap_intrinsic)
                    else
                        call emit(op)
                        if (op==effect_read.and.(work%facts(path)%category==floating.or. &
                            work%facts(path)%category==cmplx_type)) call gap(gap_environment)
                    end if
                    return
                end if
                slot=work%slots(a)
            end if
            if (slot==0.or.binding%argument_status==arguments_invalid) then
                call gap(gap_interface)
                return
            end if
            if (p==0.and.action%known) then
                call builtin_actual(path)
                return
            end if
            call dummy_effects(binding,path)
            if (p/=0) then
                if (optional_operand(p)) then
                    sig=>self%signature(binding)
                    if (.not.associated(sig)) return
                    associate(d=>sig%dummy(slot))
                        if (d%intent==intent_in.or.d%value.or.iand(d%attributes,is_pointer)/=0) return
                        source=evidence_implicit
                        phase=phase_completion
                        call emit(effect_undefine,.true.)
                    end associate
                end if
            end if
        end subroutine

        logical function optional_operand(node) result(optional)
            integer, intent(in) :: node
            integer :: p,child,other,t
            optional=.false.
            child=node
            associate(n=>work%tree%nodes,v=>self%context)
            p=n(child)%parent
            do while(p/=0)
                select case(n(p)%kind)
                case(logical_and,logical_or)
                    ! Either operand can be unnecessary. A literal identity
                    ! on the other side cannot by itself determine the result.
                    other=n(p)%child
                    if (other==child) other=n(child)%next
                    if (other==0) return
                    do while(n(other)%kind==group_node)
                        other=n(other)%child
                    end do
                    optional=.true.
                    if (n(other)%kind==literal_node) then
                        t=n(other)%token
                        select case(selector(v,v%lo(t),v%hi(t)))
                        case('.true.')
                            optional=n(p)%kind==logical_or
                        case('.false.')
                            optional=n(p)%kind==logical_and
                        end select
                    end if
                    if (optional) return
                end select
                child=p
                p=n(p)%parent
            end do
            end associate
        end function

        subroutine dummy_effects(binding,path)
            type(reference_binding), intent(in) :: binding
            integer, intent(in) :: path
            type(procedure_interface), pointer :: sig
            sig=>self%signature(binding)
            if (.not.associated(sig)) then
                call gap(gap_interface)
                return
            end if
            source=evidence_interface
            associate(d=>sig%dummy(slot))
                associate(arg=>result%subjects(subject))
                    arg%callee=max(binding%local_function,binding%local_subroutine, &
                                   binding%project_function,binding%project_subroutine)
                    arg%dummy=slot
                    arg%by_value=d%value
                end associate
                if (iand(d%attributes,is_optional)/=0) then
                    if (iand(obj%root%attributes,ior(is_optional,ior(is_allocatable,is_pointer)))/=0) then
                        optional_actual=.true.
                        call gap(gap_control)
                    end if
                end if
                if (d%value) then
                    call emit(effect_read,.true.)
                    return
                end if
                phase=phase_entry
                if (iand(d%attributes,is_pointer)/=0) then
                    if (d%intent==intent_out) call emit(effect_invalidate)
                    phase=phase_body
                    if (d%intent/=intent_out.and.iand(d%attributes,is_procedure)==0) then
                        ! Pointer IN protects the association, not its target.
                        call emit(effect_read,.true.)
                        call emit(effect_define,.true.)
                    end if
                    if (d%intent/=intent_in) then
                        call emit(effect_associate,.true.)
                        call emit(effect_disassociate,.true.)
                    end if
                    call gap(gap_alias)
                    return
                end if
                if (d%intent==intent_out) then
                    if (d%declared%category==derived) then
                        call finalize(work%facts(path))
                    end if
                    if (iand(d%attributes,is_allocatable)/=0) then
                        call emit(effect_deallocate,.true.)
                        call emit(effect_undefine,.true.)
                    else
                        call emit(effect_undefine,d%declared%category==derived.or.d%declared%category==unknown)
                    end if
                end if
                phase=phase_body
                if (d%intent/=intent_out) call emit(effect_read,.true.)
                if (d%intent/=intent_in) then
                    call emit(effect_define,.true.)
                    if (iand(d%attributes,is_allocatable)/=0) then
                        call emit(effect_allocate,.true.)
                        call emit(effect_deallocate,.true.)
                    end if
                end if
            end associate
        end subroutine
    end procedure
end submodule
