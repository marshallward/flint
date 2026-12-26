! Check an already resolved explicit interface. Association and type/rank
! applicability do not depend on the result declaration or runtime values.
module procedure_checks
    use array_specs, only: sequence_size
    use array_characteristics, only: unknown_bound
    use integer_values, only: max_integer_args
    use flint_processor, only: processor_model
    use procedure_interfaces, only: procedure_interface, dummy_characteristics
    use declared_types, only: intent_in, intent_out, intent_inout
    use array_specs, only: literal_bound
    use declarations, only: span
    use bulk_scanner, only: lower
    use declared_types, only: same_name
    use argument_reasons, only: sequence_short
    use declared_types, only: is_assumed_shape, is_assumed_type, is_unlimited, is_polymorphic, attributes_known
    use expressions, only: array_node, triplet_node
    use argument_association, only: associate_actuals, matched
    use argument_checks, only: argument_check, operand, dummy_requirement
    use expression_requirements, only: expression_requirement
    use argument_reasons, only: association, dummy_unknown, type_mismatch, kind_mismatch, kind_unknown, rank_mismatch, &
        shape_mismatch, shape_unknown, definable_required, sequence_association, pointer_required, allocatable_required
    use type_facts, only: type_fact, reference_binding, kind_default, kind_double, kind_explicit,arguments_valid
    use project_reader, only: project_lookup
    use argument_reasons, only: actual_unknown, derived_compatibility, procedure_dummy, rank_unknown
    use declared_types, only: unknown, derived, string_type, is_assumed_rank, is_optional, is_constant, &
        is_procedure, is_allocatable, is_pointer, is_target, is_assumed_size, is_input, is_protected
    use semantic_views, only: semantic_source
    use expressions, only: expression_tree, name_node, component_node, reference_node, literal_node, keyword_node, &
                           conditional_node, coindexed_node
    implicit none
    private
    public :: check_specific, applicable, compare_type, check_destination
    type(dummy_requirement), parameter :: allocatable_arg=dummy_requirement(expression_requirement(), &
        allocatable_required,allocatable_required,required=is_allocatable)
    type(dummy_requirement), parameter :: pointer_arg=dummy_requirement(expression_requirement(), &
        pointer_required,pointer_required,required=is_pointer)
contains
    ! Generic resolution compares type, kind and rank. Do not reject
    ! candidates based on definability, values, extents or availability.
    function applicable(sig,v,tree,base,facts,provider,model,lookup) result(answer)
        type(processor_model), intent(in) :: model
        integer, intent(in) :: provider
        type(project_lookup), optional, intent(inout) :: lookup
        type(procedure_interface), intent(in) :: sig
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        integer, intent(in) :: base
        type(type_fact), intent(in) :: facts(:)
        type(argument_check) :: answer
        integer :: values(size(sig%names)),status,i,j
        call associate_actuals(v,tree,base,sig%names,values,status)
        if (status/=matched) then
            call answer%reject(association)
            return
        end if
        do i=1,size(values)
            j=values(i)
            associate(d=>sig%dummy(i))
                if (j==0) then
                    if (iand(d%attributes,is_optional)==0) call answer%reject(association)
                    cycle
                end if
                if (iand(d%attributes,is_procedure)/=0) then
                    call answer%uncertain(procedure_dummy)
                    cycle
                end if
                call compare_type(answer,d,sig%names(i),facts(j),v,provider,model,lookup)
                if (iand(d%attributes,is_assumed_rank)/=0.or.sig%elemental) cycle
                if (d%declared%rank<0.or.facts(j)%rank<0) then
                    call answer%uncertain(rank_unknown)
                else if (d%declared%rank/=facts(j)%rank) then
                    call answer%reject(rank_mismatch)
                end if
            end associate
        end do
    end function

    subroutine compare_type(answer,d,name,actual,v,provider,model,lookup)
        type(processor_model), intent(in) :: model
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: provider
        type(project_lookup), optional, intent(inout) :: lookup
        type(argument_check), intent(inout) :: answer
        type(dummy_characteristics), intent(in) :: d
        character(*), intent(in) :: name
        type(type_fact), intent(in) :: actual
        type(type_fact) :: resolved
        associate(expected=>d%declared)
            if (iand(d%attributes,ior(is_unlimited,is_assumed_type))/=0) then
                if (actual%category==unknown) call answer%uncertain(actual_unknown)
                if (actual%category==derived.and.iand(d%attributes,is_assumed_type)/=0) &
                    call answer%uncertain(derived_compatibility)
                if (iand(d%attributes,ior(is_allocatable,is_pointer))/=0) call answer%uncertain(dummy_unknown)
            else if (expected%category==unknown) then
                call answer%uncertain(dummy_unknown)
            else if (actual%category==unknown) then
                call answer%uncertain(actual_unknown)
            else if (actual%category/=expected%category) then
                call answer%reject(type_mismatch)
            else if (actual%category==derived) then
                call compare_derived(expected)
            else if ((actual%kind_form==kind_default.and.expected%kind_form==kind_double).or. &
                     (actual%kind_form==kind_double.and.expected%kind_form==kind_default)) then
                if (model%real_kind==0.or.model%real_kind/=model%double_kind) call answer%reject(kind_mismatch)
            else
                if (present(lookup).and.expected%kind_form==kind_explicit.and.actual%kind_form==kind_explicit) then
                    if (actual%kind_owner/=0.and.index('0123456789',expected%kind(:1))==0) then
                        if (lookup%same_parameter(v,provider,expected%kind,actual)) return
                    end if
                end if
                resolved=expected
                if (present(lookup)) then
                    call resolved%resolve_kind(model)
                    if (allocated(d%query)) resolved%kind_value=lookup%query_value(model,provider,d%query,0)
                    if (resolved%kind_form==kind_explicit.and.resolved%kind_value==0) &
                        call lookup%resolve_selector(v,model,resolved,provider)
                end if
                call answer%matching_kind(resolved,actual,kind_mismatch,kind_unknown)
            end if
        end associate
    contains
        subroutine compare_derived(expected)
            type(type_fact), intent(in) :: expected
            integer :: definition
            ! 7.5.2.4: distinct definitions of the same name can still
            ! agree for SEQUENCE or BIND(C). CLASS can accept extensions.
            if (present(lookup)) then
                definition=lookup%dummy_definition(provider,name)
                if (definition>0.and.actual%project_definition>0) then
                    if (definition==actual%project_definition.and..not.d%parameterized) return
                    if (iand(d%attributes,is_polymorphic)==0.and.lower(lookup%type_name(definition))/= &
                        lower(lookup%type_name(actual%project_definition))) call answer%reject(type_mismatch)
                end if
            else if (expected%definition>0.and.actual%definition>0) then
                if (expected%definition==actual%definition.and..not.d%parameterized) return
                if (iand(d%attributes,is_polymorphic)==0.and.expected%type_name>0.and.actual%type_name>0) then
                    if (.not.same_name(v%text,v%lo,v%hi,v%hash,expected%type_name,actual%type_name)) &
                        call answer%reject(type_mismatch)
                end if
            end if
            call answer%uncertain(derived_compatibility)
        end subroutine
    end subroutine

    subroutine check_specific(sig,v,tree,base,facts,bindings,answer,provider,model,lookup,dummy_slots,call_slots,integer_value)
        integer, optional, intent(out) :: integer_value
        integer, optional, intent(inout) :: dummy_slots(:)
        integer, allocatable, optional, intent(out) :: call_slots(:)
        type(processor_model), intent(in) :: model
        integer, intent(in) :: provider
        type(project_lookup), optional, intent(inout) :: lookup
        type(procedure_interface), intent(in) :: sig
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        integer, intent(in) :: base
        type(type_fact), intent(in) :: facts(:)
        type(reference_binding), intent(in) :: bindings(:)
        type(argument_check), intent(out) :: answer
        integer :: values(size(sig%names)),status,i,j,k,array,arguments(max_integer_args)
        logical :: scalar_output,complete
        if (present(integer_value)) integer_value=unknown_bound
        call associate_actuals(v,tree,base,sig%names,values,status,source_slots=call_slots)
        if (status/=matched) then
            if (present(call_slots)) deallocate(call_slots)
            call answer%reject(association)
            return
        end if
        array=0
        scalar_output=.false.
        complete=.true.
        do i=1,size(values)
            j=values(i)
            associate(d=>sig%dummy(i),expected=>sig%dummy(i)%declared)
                if (j==0) then
                    if (iand(d%attributes,is_optional)==0) then
                        complete=.false.
                        call answer%reject(association)
                    end if
                    cycle
                end if
                k=operand(tree,j)
                associate(actual=>facts(j),flags=>bindings(k)%attributes)
                    if (actual%invalid_section.or.actual%shape_conflict) call answer%reject(shape_mismatch)
                    if (iand(d%attributes,is_procedure)/=0) then
                        call answer%uncertain(procedure_dummy)
                        cycle
                    end if
                    call compare_type(answer,d,sig%names(i),actual,v,provider,model,lookup)
                    if (tree%nodes(k)%kind==literal_node.and.actual%rank==0.and.actual%category==unknown) &
                        call answer%reject(type_mismatch)
                    if (sig%elemental) then
                        if (actual%rank<0) call answer%uncertain(shape_unknown)
                        if (actual%rank>0) then
                            if (array/=0) call answer%conformable(v,tree,facts,bindings,array,j,shape_mismatch,shape_unknown)
                            if (array==0) array=j
                        end if
                    else if (iand(d%attributes,is_assumed_rank)==0) then
                        if (actual%rank<0.or.expected%rank<0) then
                            call answer%uncertain(rank_unknown)
                        else if (expected%rank>0.and..not.d%assumed_shape.and. &
                                 iand(d%attributes,ior(is_pointer,is_allocatable))==0) then
                            call sequence(d,j)
                        else if (actual%rank/=expected%rank.or.(d%assumed_shape.and.tree%nodes(k)%kind==name_node.and. &
                                 iand(flags,is_assumed_size)/=0)) then
                            call answer%reject(rank_mismatch)
                        end if
                    end if
                    if (d%intent==intent_out.or.d%intent==intent_inout) then
                        if (actual%rank==0) scalar_output=.true.
                        call check_destination(answer,tree,facts,bindings,j,definable_required,actual_argument=.true.)
                    end if
                    if (iand(d%attributes,is_allocatable)/=0) then
                        if (tree%nodes(j)%kind==conditional_node) then
                            call answer%uncertain(allocatable_required)
                        else
                            call answer%check_operand(allocatable_arg,j,tree,facts,bindings)
                        end if
                    end if
                    if (iand(d%attributes,is_pointer)/=0) then
                        if (tree%nodes(j)%kind==conditional_node) then
                            call answer%uncertain(pointer_required)
                        else if (d%intent==intent_in.and.(tree%nodes(j)%kind==reference_node.or. &
                                 (tree%nodes(j)%kind==component_node.and.iand(flags,is_pointer)==0))) then
                            ! A section or component may inherit TARGET from its parent.
                            call answer%uncertain(pointer_required)
                        else if (.not.(d%intent==intent_in.and.iand(flags,is_target)/=0.and.j==k)) then
                            call answer%check_operand(pointer_arg,j,tree,facts,bindings)
                        end if
                    end if
                end associate
            end associate
        end do
        if (array/=0.and.scalar_output) call answer%reject(rank_mismatch)
        if (present(integer_value).and.allocated(sig%formula).and.answer%status==arguments_valid.and.array==0) then
            if (all(values>0).and.size(values)<=size(arguments)) then
                do i=1,size(values)
                    arguments(i)=facts(values(i))%integer_value
                end do
                integer_value=sig%integer_result(arguments(:size(values)))
            end if
        end if
        ! Association survives an independent type or definability error.
        ! Publish only a complete map for the selected specific. The direct
        ! child (including a keyword wrapper) belongs to this argument list.
        if (.not.complete) then
            if (present(call_slots)) deallocate(call_slots)
            return
        end if
        if (.not.present(dummy_slots)) return
        do i=1,size(values)
            j=values(i)
            if (j==0) cycle
            k=tree%nodes(j)%parent
            if (tree%nodes(k)%kind==keyword_node) j=k
            dummy_slots(j)=i
        end do
    contains
        ! 15.5.2.12: an assumed-size dummy takes its size from the
        ! sequence. Only explicit shape needs an independent count.
        subroutine sequence(dummy,node)
            type(dummy_characteristics), intent(in) :: dummy
            integer, intent(in) :: node
            integer :: available,base,index,axis,indices(15),n,required,bound
            logical :: assumed
            assumed=iand(dummy%attributes,is_assumed_size)/=0
            if (facts(node)%category==string_type) then
                ! Character storage units can cross element boundaries.
                if (.not.assumed.or.(facts(node)%rank==0.and.facts(node)%kind_form/=kind_default)) &
                    call answer%uncertain(sequence_association)
                return
            end if
            required=dummy%elements
            if (dummy%extent_dummy/=0) then
                bound=values(dummy%extent_dummy)
                if (bound/=0) then
                    associate(expr=>tree%nodes(operand(tree,bound)))
                        if (literal_bound(v,span(expr%first,expr%last),n)) required=max(0,n)
                    end associate
                end if
            end if
            available=-1
            if (facts(node)%rank>0) then
                if (assumed.or.required==0) return
                if (required<0) then
                    call answer%uncertain(sequence_association)
                    return
                end if
                base=operand(tree,node)
                available=sequence_size(facts(base)%rank,facts(base)%extent,facts(base)%lower)
            else
                if (assumed.and.iand(dummy%attributes,is_assumed_type)/=0) return
                if (tree%nodes(node)%kind/=reference_node) then
                    if (tree%nodes(node)%kind==component_node.or.facts(node)%category==unknown) then
                        call answer%uncertain(sequence_association)
                    else
                        call answer%reject(rank_mismatch)
                    end if
                    return
                end if
                base=tree%nodes(node)%child
                n=facts(base)%rank
                if (n<1.or.n>size(indices).or.iand(bindings(node)%attributes,attributes_known)==0) then
                    call answer%uncertain(sequence_association)
                    return
                end if
                if (iand(bindings(node)%attributes,ior(is_pointer,ior(is_assumed_shape,is_polymorphic)))/=0) then
                    call answer%reject(rank_mismatch)
                    return
                end if
                if (assumed.or.(required<=1.and.required>=0)) return
                index=tree%nodes(base)%next
                do axis=1,n
                    if (index==0) exit
                    associate(sub=>tree%nodes(index))
                        if (.not.literal_bound(v,span(sub%first,sub%last),indices(axis))) exit
                        index=sub%next
                    end associate
                end do
                if (axis>n.and.index==0) available=sequence_size(n,facts(base)%extent,facts(base)%lower,indices(:n))
            end if
            if (available<0.or.required<0) then
                call answer%uncertain(sequence_association)
            else if (available<required) then
                call answer%reject(sequence_short)
            end if
        end subroutine

    end subroutine

    ! Both an assignment and a writable dummy need a designator. A vector
    ! subscript is prohibited for the latter; assignment instead needs
    ! evidence about repeated indices.
    subroutine check_destination(answer,tree,facts,bindings,j,reason,actual_argument)
        type(argument_check), intent(inout) :: answer
        type(expression_tree), intent(in) :: tree
        type(type_fact), intent(in) :: facts(:)
        type(reference_binding), intent(in) :: bindings(:)
        integer, intent(in) :: j,reason
        logical, intent(in) :: actual_argument
        select case(tree%nodes(j)%kind)
        case(name_node)
            if (read_only(j)) call answer%reject(reason)
        case(reference_node)
            call output_reference(j)
        case(component_node)
            call output_component(j)
        case(conditional_node,coindexed_node)
            call answer%uncertain(reason)
        case default
            call answer%reject(reason)
        end select
    contains
        logical function read_only(node)
            integer, intent(in) :: node
            associate(flags=>bindings(node)%attributes)
                read_only=iand(flags,is_constant)/=0.or.(iand(flags,is_pointer)==0.and. &
                    (iand(flags,is_input)/=0.or.(bindings(node)%use_associated.and.iand(flags,is_protected)/=0)))
            end associate
        end function

        subroutine output_reference(node)
            integer, intent(in) :: node
            integer :: base
            base=tree%nodes(node)%child
            if (read_only(node).or.read_only(base)) then
                call answer%reject(reason)
                return
            end if
            associate(flags=>bindings(node)%attributes)
                if (facts(base)%rank<=0.or.iand(flags,attributes_known)==0) then
                    call answer%uncertain(reason)
                    return
                end if
            end associate
            call check_subscripts(base)
        end subroutine

        ! A component designator can be defined through a pointer
        ! even when the pointer itself is an INTENT(IN) dummy.
        subroutine output_component(node)
            integer, intent(in) :: node
            integer :: part,base
            logical :: restricted
            restricted=.false.
            part=tree%nodes(node)%child
            do while(part/=0)
                base=part
                if (tree%nodes(part)%kind==reference_node) then
                    base=tree%nodes(part)%child
                    call check_subscripts(base)
                end if
                if (tree%nodes(base)%kind/=name_node.or.facts(base)%category==unknown) then
                    call answer%uncertain(reason)
                    return
                end if
                associate(flags=>bindings(part)%attributes)
                    if (part==tree%nodes(node)%child.and.iand(flags,attributes_known)==0) &
                        call answer%uncertain(reason)
                    if (read_only(part).or.read_only(base)) restricted=.true.
                    if (iand(flags,is_pointer)/=0) restricted=.false.
                end associate
                part=tree%nodes(part)%next
            end do
            if (restricted) call answer%uncertain(reason)
        end subroutine

        subroutine check_subscripts(base)
            integer, intent(in) :: base
            integer :: sub,j,k
            logical :: known
            sub=tree%nodes(base)%next
            do while(sub/=0)
                if (tree%nodes(sub)%kind/=triplet_node) then
                    if (facts(sub)%rank>0.and.actual_argument) then
                        call answer%reject(reason)
                    else if (facts(sub)%rank==1.and.tree%nodes(sub)%kind==array_node) then
                        ! 9.5.3.4.3: repeated indices cannot define a section.
                        known=facts(sub)%extent(1)>=0.and.facts(sub)%extent(1)<=256
                        j=tree%nodes(sub)%child
                        do while(j/=0.and.known)
                            known=facts(j)%integer_value/=unknown_bound
                            k=tree%nodes(sub)%child
                            do while(k/=j.and.known)
                                if (facts(k)%integer_value==facts(j)%integer_value) call answer%reject(reason)
                                k=tree%nodes(k)%next
                            end do
                            j=tree%nodes(j)%next
                        end do
                        if (.not.known) call answer%uncertain(reason)
                    else if (facts(sub)%rank/=0) then
                        call answer%uncertain(reason)
                    end if
                end if
                sub=tree%nodes(sub)%next
            end do
        end subroutine
    end subroutine
end module
