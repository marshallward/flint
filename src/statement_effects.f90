submodule (flint_semantics) statement_effect_analysis
    use flint_effects, only: effect_event, effect_subject, effect_read, effect_define, effect_undefine, &
        effect_allocate, effect_deallocate, effect_associate, effect_disassociate, effect_invalidate, &
        effect_invoke, effect_target, effect_shape, effect_presence, effect_allocation, effect_association, &
        effect_io, effect_sync, effect_finalize, effect_ieee, phase_evaluate, phase_entry, phase_body, &
        phase_success, phase_error, evidence_direct, evidence_interface, evidence_intrinsic, evidence_implicit, &
        gap_syntax, gap_identity, gap_interface, gap_body, gap_implicit, gap_control, gap_io, gap_intrinsic, &
        gap_statement, gap_alias, gap_environment
    use expression_access, only: read_value, write_value, base, call_site, actual, uncertain, allocate_object, &
        deallocate_object, pointer_access=>pointer, target_access=>target, update
    use expressions, only: keyword_node, conditional_node, defined_unary, defined_binary, implied_do_node, &
        power, multiply, divide
    use flint_roles, only: role_condition, role_mask, role_lhs, role_nullify, role_input, role_unit, role_iomsg, &
        role_errmsg, role_newunit, role_id, role_iostat, role_stat, role_source, role_loop_variable, role_target
    use flint_statements, only: stmt_where_stmt, stmt_where, stmt_if, stmt_nullify, stmt_do, stmt_branch, &
        stmt_select, stmt_guard, stmt_forall, stmt_forall_stmt, stmt_critical, stmt_change, stmt_end_construct, &
        stmt_allocate, stmt_deallocate, stmt_read, stmt_write, stmt_endfile, stmt_lock, stmt_notify_wait
    use binding_maps, only: intrinsic_binding
    use declared_types, only: derived, unknown, string_type, floating, cmplx_type
    use type_facts, only: selector
    use intrinsic_catalog, only: intrinsic_id, procedures, size_check, shape_check, lbound_check, ubound_check, &
        present_check, allocated_check, associated_check, rank_check, forms, contextual
    use intrinsic_arguments, only: argument_map, match_arguments, matched
    use flint_effects, only: select_component, select_index, select_range, select_vector, select_image, &
        select_indirect, select_unknown
    implicit none
contains
    module procedure collect_effects
        integer :: current,shift,kind,k,i,role,guard,outer,parent,position,slot,subject,source,phase,association
        integer, allocatable :: mapping(:)
        type(reference_binding) :: callee
        type(effect_subject) :: obj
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
        outer=0
        outer_mask=.false.
        parent=self%scopes(current)%parent
        do while(parent>0)
            if (parent==self%scopes(current)%scope) exit
            if (outer==0) outer=parent
            if (self%scopes(parent)%kind==stmt_where) outer_mask=.true.
            if (self%scopes(parent)%parent>=parent) exit
            parent=self%scopes(parent)%parent
        end do
        guard=outer
        masked=outer_mask
        if (outer/=0) call gap(gap_control)
        if (self%items(s)%action/=0) then
            guard=current
            masked=masked.or.self%items(s)%kind==stmt_where_stmt
        end if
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
        case(stmt_assignment,stmt_call,stmt_nullify,stmt_if,stmt_where)
        case(stmt_do,stmt_branch,stmt_select,stmt_guard,stmt_forall,stmt_forall_stmt)
            call gap(gap_control)
        case(stmt_critical,stmt_change,stmt_end_construct)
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
            if (subject/=0) then
                if (role==role_condition.or.role==role_mask) then
                    event%guard=outer
                    event%masked=outer_mask
                end if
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
                    role=role,image=image_token(tree,id),alias=work%facts(id)%associate_token, &
                    selected=n(path)%kind/=name_node,selector=work%selectors(id))
                ptr=iand(b(part)%attributes,is_pointer)/=0
                alloc=iand(b(part)%attributes,is_allocatable)/=0
                obj%first=result%nselections+1
                if (mode/=call_site) call selections(path,root)
                obj%last=result%nselections
                if (obj%indirect.or.obj%alias/=0.or.obj%image/=0) call gap(gap_alias)
                if (mode/=call_site.and.b(root)%declaration_token==0.and.b(root)%object_slot==0) call gap(gap_identity)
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
                            call emit(effect_allocate,.true.)
                            source=evidence_direct
                        end if
                        if (category==derived) call emit(effect_finalize,.true.)
                        call emit(effect_define,complex_object)
                    case(role_loop_variable)
                        call emit(effect_define)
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
                    else
                        if (category==derived) call emit(effect_finalize,.true.)
                        call emit(effect_deallocate)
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
                    call gap(gap_statement)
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
