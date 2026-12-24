! Check associated actuals independently of the result rule. The only
! procedure-specific code here concerns relations between arguments.
module intrinsic_checks
    use intrinsic_catalog, only: size_check
    use intrinsic_arguments, only: argument_map, matched
    use argument_checks, only: argument_check, dummy_requirement, check_arguments, operand, literal_axis
    use expression_requirements, only: expression_requirement, require_integer, require_scalar, require_array
    use type_facts, only: type_fact, reference_binding
    use declared_types, only: is_assumed_size, is_constant
    use semantic_views, only: semantic_source
    use expressions, only: expression_tree, name_node
    implicit none
    private
    public :: check_intrinsic, argument_reason_label
    integer, parameter :: association=1, array_required=2, array_unknown=3, availability=4, &
        assumed_size_dim=5, dim_integer=6, dim_range=7, dim_unknown=8, kind_integer=9, &
        kind_constant=10, kind_unknown=11
    character(24), parameter :: argument_reason_label(0:11)=[character(24) :: '', 'association', &
        'array_required','array_unknown','array_availability','assumed_size_dim','dim_integer_scalar', &
        'dim_range','dim_unknown','kind_integer_scalar','kind_constant','kind_unknown']
    type(expression_requirement), parameter :: scalar_integer=expression_requirement( &
        category=require_integer,rank=require_scalar)
    ! J3/24-007 16.9.194, in dummy order regardless of keyword order.
    type(dummy_requirement), parameter :: size_args(*)=[ &
        dummy_requirement(expression_requirement(rank=require_array),array_required,array_unknown, &
                          availability=availability,allow_assumed_rank=.true.), &
        dummy_requirement(scalar_integer,dim_integer,dim_unknown), &
        dummy_requirement(scalar_integer,kind_integer,kind_unknown,required=is_constant,attribute_conflict=kind_constant)]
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
        select case(check)
        case(size_check)
            answer=check_arguments(size_args,args%value,tree,facts,bindings)
            a=operand(tree,args%value(1))
            d=args%value(2)
            rank=facts(a)%rank
            assumed_size=tree%nodes(a)%kind==name_node.and.iand(bindings(a)%attributes,is_assumed_size)/=0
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
end module
