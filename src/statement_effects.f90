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
        power, multiply, divide
    use flint_roles, only: role_condition, role_mask, role_lhs, role_nullify, role_input, role_unit, role_iomsg, &
        role_errmsg, role_newunit, role_id, role_iostat, role_stat, role_source, role_loop_variable, role_target, &
        role_association
    use flint_statements, only: stmt_where_stmt, stmt_where, stmt_if, stmt_nullify, stmt_do, stmt_branch, &
        stmt_select, stmt_guard, stmt_forall, stmt_forall_stmt, stmt_critical, stmt_change, stmt_end_construct, &
        stmt_allocate, stmt_deallocate, stmt_read, stmt_write, stmt_endfile, stmt_lock, stmt_notify_wait
    use binding_maps, only: intrinsic_binding
    use declared_types, only: derived, unknown, string_type, floating, cmplx_type, is_constant
    use type_facts, only: selector
    use intrinsic_catalog, only: intrinsic_id, procedures, size_check, shape_check, lbound_check, ubound_check, &
        present_check, allocated_check, associated_check, rank_check, forms, contextual
    use intrinsic_arguments, only: argument_map, match_arguments, matched
    use flint_effects, only: select_component, select_index, select_range, select_vector, select_image, &
        select_indirect, select_unknown
    use flint_effects, only: effect_control, condition_true, condition_false, mask_true, mask_false, &
        loop_iteration, selected_arm
    use flint_statements, only: stmt_associate, stmt_block, stmt_if_stmt
    use control_syntax, only: control_header, read_control, loop_control, read_loop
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
                call result%add_control(p,p,loop_iteration)
                loop=read_loop(idx%context,idx%scopes(p)%code,idx%context%stmt(p+1))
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

    ! Only a bare variable selector can be substituted here. In particular
    ! a pointer selector freezes its target on entry, and (x) is a value.
    ! Infer at the opening, outside the alias's own visibility interval.
    subroutine associate_root(idx,obj)
        class(semantic_index), intent(in) :: idx
        type(effect_subject), intent(inout) :: obj
        type(expression_tree) :: tree
        type(type_fact), allocatable :: facts(:)
        type(reference_binding) :: ref(1)
        integer :: k,t,opening
        t=obj%alias
        do k=idx%aliases%count,1,-1
            if (idx%aliases%names(k)%token/=t) cycle
            opening=idx%aliases%names(k)%opening
            if (idx%scopes(opening)%kind/=stmt_associate) return
            associate(tokens=>idx%aliases%sources(k))
                if (tokens%first==0.or.tokens%first/=tokens%last) return
                call read_expression(idx%context,tokens,tree)
            end associate
            if (tree%root==0.or.tree%count/=1) return
            if (tree%nodes(tree%root)%kind/=name_node) return
            ref=reference_binding()
            call infer_types(idx%context,tree,idx%scopes,idx%scopes(opening)%scope,idx%names,facts, &
                             idx%aliases,idx%lookup,ref,access=.true.)
            t=facts(1)%associate_token
            if (t/=0) cycle
            if (iand(ref(1)%attributes,ior(is_pointer,is_constant))/=0) return
            if (ref(1)%declaration_token/=0.or.ref(1)%object_slot/=0) obj%root=ref(1)
            return
        end do
    end subroutine

    module procedure collect_effects
        integer :: current,shift,kind,k,i,role,guard,outer,depth,position,slot,subject,source,phase,association
        integer, allocatable :: mapping(:)
        type(reference_binding) :: callee
        type(effect_subject) :: obj
        type(loop_control) :: loop
        type(control_header) :: header
        logical :: masked,outer_mask,conditional,has_source,ieee,optional_actual
        if (.not.self%typed.or..not.self%trees) error stop 'statement_effects requires trees and types'
        result%statement=s
        result%count=0
        result%nsubjects=0
        result%nselections=0
        result%gaps=0
        call self%translate(s,current,shift)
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
        position=0
        association=0
        optional_actual=.false.
        subject=0
        slot=0
        phase=phase_evaluate
        source=evidence_direct
        conditional=.false.
        has_source=.false.
        select case(kind)
        case(stmt_assignment,stmt_call,stmt_nullify,stmt_branch)
        case(stmt_if,stmt_where,stmt_associate)
            if (self%scopes(current)%closing==0) call gap(gap_control)
        case(stmt_do)
            loop=read_loop(self%context,self%scopes(current)%code,self%context%stmt(current+1))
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
            call gap(gap_io)
        case(stmt_lock:stmt_notify_wait)
            call emit(effect_sync)
            call gap(gap_environment)
        case default
            call gap(gap_statement)
            return
        end select
        do k=1,work%regions%count
            associate(r=>work%regions%items(k))
                role=r%role
                if (role==role_argument) position=position+1
                if (role==role_callee) then
                    ! Get the CALL map once, without inferring the callee a second time.
                    callee=self%call_binding(s,mapping)
                    if (allocated(mapping)) then
                        if (size(mapping)/=count(work%regions%items(:work%regions%count)%role==role_argument)) &
                            deallocate(mapping)
                    end if
                    if (.not.allocated(mapping).or.callee%argument_status==arguments_invalid) call gap(gap_interface)
                    call gap(gap_body)
                    obj=effect_subject(root=callee,tokens=span(r%tokens%first+shift,r%tokens%last+shift), &
                                       token=r%tokens%first+shift,role=role)
                    call result%add_subject(obj)
                    subject=result%nsubjects
                    call emit(effect_invoke)
                    cycle
                end if
                call self%expression(s,r,work%tree,work%facts,work%refs,work%access,work%selectors,dummy_slots=work%slots)
            end associate
            if (work%tree%root==0) then
                call gap(gap_syntax)
                cycle
            end if
            conditional=.false.
            ieee=.false.
            do i=1,work%tree%count
                select case(work%tree%nodes(i)%kind)
                case(conditional_node,implied_do_node)
                    conditional=.true.
                    call gap(gap_control)
                case(defined_unary,defined_binary)
                    call gap(gap_body)
                case(add,subtract,multiply,divide,power)
                    if (work%facts(i)%category==floating.or.work%facts(i)%category==cmplx_type) ieee=.true.
                end select
            end do
            if (ieee) then
                subject=0
                source=evidence_implicit
                call emit(effect_ieee,.true.)
                call gap(gap_environment)
            end if
            do i=1,work%tree%count
                if (work%tree%nodes(i)%kind/=name_node) cycle
                if (work%access(i)==base.or.work%refs(i)%kind==complex_part_binding) cycle
                call occurrence(i)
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
    contains
        subroutine gap(flag)
            integer, intent(in) :: flag
            result%gaps=ior(result%gaps,flag)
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
            call result%append(event)
        end subroutine

        subroutine occurrence(id)
            integer, intent(in) :: id
            integer :: part,path,root,p,mode,category,key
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
                if (obj%alias/=0) then
                    obj%root=reference_binding()
                    call associate_root(self,obj)
                    if (obj%root%declaration_token==0.and.obj%root%object_slot==0) call gap(gap_alias)
                end if
                ptr=iand(b(part)%attributes,is_pointer)/=0
                alloc=iand(b(part)%attributes,is_allocatable)/=0
                obj%first=result%nselections+1
                if (mode/=call_site) call selections(path,root)
                obj%last=result%nselections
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
                        if (alloc.and.part==id) then
                            source=evidence_implicit
                            call emit(effect_deallocate,.true.)
                            call emit(effect_undefine,.true.)
                            call emit(effect_allocate,.true.)
                            source=evidence_direct
                        end if
                        if (category==derived) call emit(effect_finalize,.true.)
                        call emit(effect_define,complex_object)
                    case(role_loop_variable)
                        call emit(effect_define)
                        if (kind==stmt_do.and.loop%variable/=0) then
                            phase=phase_iteration
                            source=evidence_implicit
                            call emit(effect_read)
                            call emit(effect_define)
                        end if
                    case(role_input)
                        phase=phase_success
                        call emit(effect_define,.true.)
                        phase=phase_error
                        call emit(effect_undefine,.true.)
                    case(role_errmsg,role_iomsg)
                        phase=phase_error
                        call emit(effect_define)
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
                        if (category==derived) call emit(effect_finalize,.true.)
                        call emit(effect_deallocate)
                        if (alloc) call emit(effect_undefine)
                        if (ptr) call emit(effect_disassociate)
                    end if
                case(call_site)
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
                        if (inquiry(part)==0) call gap(gap_intrinsic)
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
                        call result%select_part(which,n(c)%first,n(c)%last)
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
            associate(v=>self%context)
                key=intrinsic_id(selector(v,v%lo(t),v%hi(t)))
            end associate
        end function

        integer function inquiry(ref,arg) result(op)
            integer, intent(in) :: ref
            integer, optional, intent(in) :: arg
            type(argument_map) :: args
            integer :: key
            op=0
            key=catalog_key(ref)
            if (key==0) return
            select case(procedures(key)%check)
            case(size_check,shape_check,lbound_check,ubound_check,rank_check)
                op=effect_shape
            case(present_check)
                op=effect_presence
            case(allocated_check)
                op=effect_allocation
            case(associated_check)
                op=effect_association
            end select
            if (.not.present(arg).or.op==0) return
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
                if (binding%kind==intrinsic_binding) then
                    source=evidence_intrinsic
                    op=inquiry(p,path)
                    if (op==0) then
                        call gap(gap_intrinsic)
                    else
                        call emit(op)
                    end if
                    return
                end if
                slot=work%slots(a)
            end if
            if (slot==0.or.binding%argument_status==arguments_invalid) then
                call gap(gap_interface)
                return
            end if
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
                        call emit(effect_finalize,.true.)
                        call gap(gap_implicit)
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
