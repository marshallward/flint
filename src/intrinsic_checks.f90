! Check associated actuals independently of the result rule. Use dummy
! requirements for individual operands and check relations after matching.
module intrinsic_checks
    use intrinsic_catalog, only: size_check, present_check, allocated_check, associated_check, kind_check, rank_check, shape_check
    use intrinsic_arguments, only: argument_map, matched
    use argument_checks, only: argument_check, dummy_requirement, check_arguments, operand, literal_axis
    use expression_requirements, only: expression_requirement, require_integer, require_scalar, require_array
    use type_facts, only: type_fact, reference_binding, kind_explicit
    use declared_types, only: is_assumed_size, is_constant, attributes_known, is_pointer, is_target, is_optional, &
                              is_allocatable, is_dummy, is_procedure, is_assumed_type, is_unlimited, unknown, derived
    use semantic_views, only: semantic_source
    use expressions, only: expression_tree, name_node, literal_node, component_node, reference_node, triplet_node
    implicit none
    private
    public :: check_intrinsic, argument_reason_label
    integer, parameter :: association=1, array_required=2, array_unknown=3, availability=4, &
        assumed_size_dim=5, dim_integer=6, dim_range=7, dim_unknown=8, kind_integer=9, &
        kind_constant=10, kind_unknown=11, optional_dummy=12, allocatable_required=13, allocated_rank=14, &
        pointer_required=15, target_required=16, target_rank=17, target_type=18, target_kind=19, pointer_status=20, &
        intrinsic_type=21, data_object=22, source_assumed_size=23, source_unknown=24, source_availability=25
    character(24), parameter :: argument_reason_label(0:25)=[character(24) :: '', 'association', &
        'array_required','array_unknown','array_availability','assumed_size_dim','dim_integer_scalar', &
        'dim_range','dim_unknown','kind_integer_scalar','kind_constant','kind_unknown', &
        'optional_dummy','allocatable_required','allocated_rank','pointer_required','target_required', &
        'target_rank','target_type','target_kind','pointer_status','intrinsic_type','data_object', &
        'source_assumed_size','source_unknown','source_availability']
    type(expression_requirement), parameter :: scalar_integer=expression_requirement( &
        category=require_integer,rank=require_scalar)
    type(expression_requirement), parameter :: any_type=expression_requirement()
    type(dummy_requirement), parameter :: integer_kind=dummy_requirement(scalar_integer,kind_integer,kind_unknown, &
        required=is_constant,attribute_conflict=kind_constant)
    type(dummy_requirement), parameter :: present_args(*)=[dummy_requirement(any_type,optional_dummy,optional_dummy, &
        required=ior(is_optional,is_dummy),name_only=.true.)]
    type(dummy_requirement), parameter :: allocated_args(*)=[dummy_requirement(any_type,allocatable_required, &
        allocatable_required,required=is_allocatable)]
    type(dummy_requirement), parameter :: pointer_args(*)=[dummy_requirement(any_type,pointer_required, &
        pointer_required,required=is_pointer)]
    type(dummy_requirement), parameter :: shape_args(*)=[dummy_requirement(any_type,data_object,source_unknown, &
        availability=source_availability),integer_kind]
    ! J3/24-007 16.9.194, in dummy order regardless of keyword order.
    type(dummy_requirement), parameter :: size_args(*)=[ &
        dummy_requirement(expression_requirement(rank=require_array),array_required,array_unknown, &
                          availability=availability,allow_assumed_rank=.true.), &
        dummy_requirement(scalar_integer,dim_integer,dim_unknown), &
        integer_kind]
contains
    function check_intrinsic(check,args,v,tree,facts,bindings) result(answer)
        integer, intent(in) :: check
        type(argument_map), intent(in) :: args
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        type(type_fact), intent(in) :: facts(:)
        type(reference_binding), intent(in) :: bindings(:)
        type(argument_check) :: answer
        integer :: a,d,axis,rank
        logical :: assumed_size
        if (args%status/=matched) then
            call answer%reject(association)
            return
        end if
        a=operand(tree,args%value(1))
        rank=facts(a)%rank
        ! A typeless BOZ literal has scalar rank but no data type (C7119).
        if (tree%nodes(a)%kind==literal_node.and.rank==0.and.facts(a)%category==unknown) then
            call answer%reject(data_object)
            return
        end if
        assumed_size=tree%nodes(a)%kind==name_node.and.iand(bindings(a)%attributes,is_assumed_size)/=0
        select case(check)
        case(present_check)
            answer=check_arguments(present_args,args%value,tree,facts,bindings)
        case(allocated_check)
            answer=check_arguments(allocated_args,args%value,tree,facts,bindings)
            if (args%by_name(1)) then
                if (rank<0) then
                    call answer%uncertain(allocated_rank)
                else if (args%alternate.neqv.(rank==0)) then
                    call answer%reject(allocated_rank)
                end if
            end if
        case(associated_check)
            answer=check_arguments(pointer_args,args%value,tree,facts,bindings)
            if (args%value(2)/=0) call check_target(answer,a,args%value(2),tree,facts,bindings)
            ! A declaration cannot establish that association status is defined.
            call answer%uncertain(pointer_status)
        case(kind_check)
            if (iand(bindings(a)%attributes,ior(is_assumed_type,is_procedure))/=0.and. &
                tree%nodes(a)%kind==name_node) call answer%reject(intrinsic_type)
            if (facts(a)%category==derived) call answer%reject(intrinsic_type)
            if (facts(a)%category==unknown) call answer%uncertain(intrinsic_type)
        case(rank_check,shape_check)
            if (check==shape_check) then
                answer=check_arguments(shape_args,args%value,tree,facts,bindings)
                if (assumed_size) call answer%reject(source_assumed_size)
            end if
            if (tree%nodes(a)%kind==name_node.and.iand(bindings(a)%attributes,is_procedure)/=0) &
                call answer%reject(data_object)
            if (facts(a)%category==unknown.and.iand(bindings(a)%attributes,ior(is_assumed_type,is_unlimited))==0) &
                call answer%uncertain(data_object)
        case(size_check)
            answer=check_arguments(size_args,args%value,tree,facts,bindings)
            d=args%value(2)
            if (d==0) then
                if (assumed_size) call answer%reject(assumed_size_dim)
            else if (literal_axis(v,tree,d,axis)) then
                if (axis<1.or.(rank>=0.and.axis>rank)) call answer%reject(dim_range)
                if (assumed_size.and.axis==rank) call answer%reject(assumed_size_dim)
                if (rank<0) call answer%uncertain(dim_unknown)
            else
                call answer%uncertain(dim_unknown)
            end if
        case default
            error stop 'Missing intrinsic argument checker'
        end select
    end function

    ! 16.9.20: reject provable data pointer incompatibilities. Procedure
    ! interfaces and pointer-valued functions can need more evidence.
    subroutine check_target(answer,p,t,tree,facts,bindings)
        type(argument_check), intent(inout) :: answer
        integer, intent(in) :: p,t
        type(expression_tree), intent(in) :: tree
        type(type_fact), intent(in) :: facts(:)
        type(reference_binding), intent(in) :: bindings(:)
        integer :: base,j
        select case(tree%nodes(t)%kind)
        case(name_node,component_node,reference_node)
        case default
            call answer%reject(target_required)
            return
        end select
        if (iand(bindings(p)%attributes,is_procedure)/=0) then
            call answer%uncertain(target_type)
            return
        end if
        if (tree%nodes(t)%kind==reference_node) then
            base=tree%nodes(t)%child
            if (facts(base)%rank>0) then
                j=tree%nodes(base)%next
                do while (j/=0)
                    if (tree%nodes(j)%kind/=triplet_node.and.facts(j)%rank>0) call answer%reject(target_required)
                    j=tree%nodes(j)%next
                end do
            end if
        end if
        associate(flags=>bindings(t)%attributes)
            if (iand(flags,attributes_known)/=0.and.iand(flags,ior(is_pointer,is_target))==0.and. &
                tree%nodes(t)%kind/=component_node) call answer%reject(target_required)
        end associate
        associate(x=>facts(p),y=>facts(t))
            if (x%rank>=0.and.y%rank>=0.and.x%rank/=y%rank) call answer%reject(target_rank)
            if (iand(bindings(p)%attributes,is_unlimited)/=0) return
            if (x%category==unknown.or.y%category==unknown) return
            if (x%category/=y%category) call answer%reject(target_type)
            if (x%category==derived.or.y%category==derived) return
            if (x%kind_form/=kind_explicit.or.y%kind_form/=kind_explicit) return
            ! Compare only decimal selectors. Symbolic selectors may be aliases.
            if (verify(trim(x%kind),'0123456789')/=0.or.verify(trim(y%kind),'0123456789')/=0) return
            if (significant(x%kind)/=significant(y%kind)) call answer%reject(target_kind)
        end associate
    end subroutine

    pure function significant(digits) result(value)
        character(*), intent(in) :: digits
        character(len(digits)) :: value
        integer :: first
        first=verify(digits,'0')
        value=''
        if (first>0) value=digits(first:)
    end function
end module
