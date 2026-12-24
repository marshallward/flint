! Check an already resolved explicit interface. Association and type/rank
! applicability do not depend on the result declaration or runtime values.
module procedure_checks
    use procedure_interfaces, only: procedure_interface, intent_in, intent_out, intent_inout
    use argument_association, only: associate_actuals, matched
    use argument_checks, only: argument_check, operand, dummy_requirement
    use expression_requirements, only: expression_requirement
    use argument_reasons, only: association, dummy_unknown, type_mismatch, kind_mismatch, kind_unknown, rank_mismatch, &
        shape_mismatch, shape_unknown, definable_required, sequence_association, pointer_required, allocatable_required
    use type_facts, only: type_fact, reference_binding, kind_default, kind_double, kind_explicit
    use project_reader, only: project_lookup
    use argument_reasons, only: actual_unknown, derived_compatibility, procedure_dummy, rank_unknown
    use declared_types, only: unknown, derived, string_type, is_assumed_rank, is_optional, is_constant, &
        is_procedure, is_allocatable, is_pointer, is_target, is_assumed_size, is_input
    use semantic_views, only: semantic_source
    use expressions, only: expression_tree, name_node, component_node, reference_node, literal_node, &
                           conditional_node, coindexed_node
    implicit none
    private
    public :: check_specific, applicable
    type(dummy_requirement), parameter :: allocatable_arg=dummy_requirement(expression_requirement(), &
        allocatable_required,allocatable_required,required=is_allocatable)
    type(dummy_requirement), parameter :: pointer_arg=dummy_requirement(expression_requirement(), &
        pointer_required,pointer_required,required=is_pointer)
contains
    ! Generic resolution compares type, kind and rank. Do not reject
    ! candidates based on definability, values, extents or availability.
    function applicable(sig,v,tree,base,facts,provider,lookup) result(answer)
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
                call compare_type(answer,d%declared,facts(j),v,provider,lookup)
                if (iand(d%attributes,is_assumed_rank)/=0.or.sig%elemental) cycle
                if (d%declared%rank<0.or.facts(j)%rank<0) then
                    call answer%uncertain(rank_unknown)
                else if (d%declared%rank/=facts(j)%rank) then
                    call answer%reject(rank_mismatch)
                end if
            end associate
        end do
    end function

    subroutine compare_type(answer,expected,actual,v,provider,lookup)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: provider
        type(project_lookup), optional, intent(inout) :: lookup
        type(argument_check), intent(inout) :: answer
        type(type_fact), intent(in) :: expected,actual
        if (expected%category==unknown) then
            call answer%uncertain(dummy_unknown)
        else if (actual%category==unknown) then
            call answer%uncertain(actual_unknown)
        else if (actual%category/=expected%category) then
            call answer%reject(type_mismatch)
        else if (actual%category==derived) then
            call answer%uncertain(derived_compatibility)
        else if ((actual%kind_form==kind_default.and.expected%kind_form==kind_double).or. &
                 (actual%kind_form==kind_double.and.expected%kind_form==kind_default)) then
            call answer%reject(kind_mismatch)
        else
            if (present(lookup).and.expected%kind_form==kind_explicit.and.actual%kind_form==kind_explicit) then
                if (actual%kind_owner/=0.and.index('0123456789',expected%kind(:1))==0) then
                    if (lookup%same_parameter(v,provider,expected%kind,actual)) return
                end if
            end if
            call answer%matching_kind(expected,actual,kind_mismatch,kind_unknown)
        end if
    end subroutine

    subroutine check_specific(sig,v,tree,base,facts,bindings,answer,provider,lookup)
        integer, intent(in) :: provider
        type(project_lookup), optional, intent(inout) :: lookup
        type(procedure_interface), intent(in) :: sig
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        integer, intent(in) :: base
        type(type_fact), intent(in) :: facts(:)
        type(reference_binding), intent(in) :: bindings(:)
        type(argument_check), intent(out) :: answer
        integer :: values(size(sig%names)),status,i,j,k,array
        logical :: scalar_output
        call associate_actuals(v,tree,base,sig%names,values,status)
        if (status/=matched) then
            call answer%reject(association)
            return
        end if
        array=0
        scalar_output=.false.
        do i=1,size(values)
            j=values(i)
            associate(d=>sig%dummy(i),expected=>sig%dummy(i)%declared)
                if (j==0) then
                    if (iand(d%attributes,is_optional)==0) call answer%reject(association)
                    cycle
                end if
                k=operand(tree,j)
                associate(actual=>facts(j),flags=>bindings(k)%attributes)
                    if (iand(d%attributes,is_procedure)/=0) then
                        call answer%uncertain(procedure_dummy)
                        cycle
                    end if
                    call compare_type(answer,expected,actual,v,provider,lookup)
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
                            ! Explicit shape and assumed size admit sequence
                            ! association, including some element references.
                            if (actual%rank==0.and.actual%category/=string_type.and. &
                                tree%nodes(j)%kind/=reference_node) then
                                call answer%reject(rank_mismatch)
                            else
                                call answer%uncertain(sequence_association)
                            end if
                        else if (actual%rank/=expected%rank.or.(d%assumed_shape.and.tree%nodes(k)%kind==name_node.and. &
                                 iand(flags,is_assumed_size)/=0)) then
                            call answer%reject(rank_mismatch)
                        end if
                    end if
                    if (d%intent==intent_out.or.d%intent==intent_inout) then
                        if (actual%rank==0) scalar_output=.true.
                        select case(tree%nodes(j)%kind)
                        case(name_node)
                            if (iand(flags,is_constant)/=0.or.(iand(flags,is_input)/=0.and. &
                                iand(flags,is_pointer)==0)) call answer%reject(definable_required)
                        case(reference_node,component_node,conditional_node,coindexed_node)
                            call answer%uncertain(definable_required)
                        case default
                            call answer%reject(definable_required)
                        end select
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
    end subroutine
end module
