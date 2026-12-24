! Check associated actuals independently of the result rule. Use dummy
! requirements for individual operands and check relations after matching.
module intrinsic_checks
    use intrinsic_catalog, only: abs_check, real_complex_check, real_check, complex_check, sqrt_check, log_check, &
                                 unit_check, real_unit_check, positive_check, gamma_check
    use expression_requirements, only: require_real, require_complex, require_real_complex
    use declared_types, only: cmplx_type
    use argument_checks, only: signed_literal
    use flint_lexical, only: lexical_form, integer_rule, real_rule
    use intrinsic_catalog, only: size_check, present_check, allocated_check, associated_check, kind_check, rank_check, shape_check
    use intrinsic_catalog, only: lbound_check, ubound_check, logical_check, count_check, numeric_check, ordered_check
    use intrinsic_arguments, only: argument_map, matched
    use argument_checks, only: argument_check, dummy_requirement, check_arguments, operand, literal_axis
    use expression_requirements, only: expression_requirement, require_integer, require_scalar, require_array
    use expression_requirements, only: require_logical, require_numeric, require_ordered
    use declared_types, only: is_assumed_rank
    use type_facts, only: type_fact, reference_binding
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
        intrinsic_type=21, data_object=22, source_assumed_size=23, source_unknown=24, source_availability=25, &
        dim_optional=26, logical_array=27, numeric_array=28, ordered_array=29, mask_logical=30, mask_unknown=31, &
        mask_shape=32, mask_shape_unknown=33, dim_or_mask=34, reduction_shape=35, numeric_required=36, &
        real_required=37, complex_required=38, real_complex_required=39, value_domain=40
    character(24), parameter :: argument_reason_label(0:40)=[character(24) :: '', 'association', &
        'array_required','array_unknown','array_availability','assumed_size_dim','dim_integer_scalar', &
        'dim_range','dim_unknown','kind_integer_scalar','kind_constant','kind_unknown', &
        'optional_dummy','allocatable_required','allocated_rank','pointer_required','target_required', &
        'target_rank','target_type','target_kind','pointer_status','intrinsic_type','data_object', &
        'source_assumed_size','source_unknown','source_availability','dim_optional','logical_array', &
        'numeric_array','ordered_array','mask_logical','mask_unknown','mask_shape','mask_shape_unknown', &
        'dim_or_mask','reduction_shape','numeric_required','real_required','complex_required', &
        'real_or_complex_required','value_domain']
    type(dummy_requirement), parameter :: numeric_arg=dummy_requirement(expression_requirement(category=require_numeric), &
        numeric_required,source_unknown,availability=source_availability), &
        real_arg=dummy_requirement(expression_requirement(category=require_real),real_required,source_unknown, &
        availability=source_availability), &
        complex_arg=dummy_requirement(expression_requirement(category=require_complex),complex_required,source_unknown, &
        availability=source_availability), &
        real_complex_arg=dummy_requirement(expression_requirement(category=require_real_complex), &
        real_complex_required,source_unknown,availability=source_availability)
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
    type(dummy_requirement), parameter :: dimension_arg=dummy_requirement(scalar_integer,dim_integer,dim_unknown)
    type(dummy_requirement), parameter :: optional_mask=dummy_requirement( &
        expression_requirement(category=require_logical),mask_logical,mask_unknown,availability=mask_unknown)
    ! In dummy order regardless of keyword order. An absent slot costs no check.
    type(dummy_requirement), parameter :: size_args(*)=[ &
        dummy_requirement(expression_requirement(rank=require_array),array_required,array_unknown, &
                          availability=availability,allow_assumed_rank=.true.), &
        dimension_arg,integer_kind]
    type(dummy_requirement), parameter :: logical_args(*)=[ &
        dummy_requirement(expression_requirement(category=require_logical,rank=require_array), &
                          logical_array,array_unknown,availability=availability),dimension_arg,integer_kind]
    type(dummy_requirement), parameter :: numeric_args(*)=[ &
        dummy_requirement(expression_requirement(category=require_numeric,rank=require_array), &
                          numeric_array,array_unknown,availability=availability),dimension_arg,optional_mask]
    type(dummy_requirement), parameter :: ordered_args(*)=[ &
        dummy_requirement(expression_requirement(category=require_ordered,rank=require_array), &
                          ordered_array,array_unknown,availability=availability),dimension_arg,optional_mask]
contains
    function check_intrinsic(check,args,v,tree,facts,bindings) result(answer)
        integer, intent(in) :: check
        type(argument_map), intent(in) :: args
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        type(type_fact), intent(in) :: facts(:)
        type(reference_binding), intent(in) :: bindings(:)
        type(argument_check) :: answer
        integer :: a,rank,m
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
        case(abs_check,real_complex_check,real_check,complex_check,sqrt_check,log_check,unit_check, &
             real_unit_check,positive_check,gamma_check)
            select case(check)
            case(abs_check)
                answer=check_arguments([numeric_arg],args%value,tree,facts,bindings)
            case(complex_check)
                answer=check_arguments([complex_arg],args%value,tree,facts,bindings)
            case(real_check,real_unit_check,positive_check,gamma_check)
                answer=check_arguments([real_arg],args%value,tree,facts,bindings)
            case default
                answer=check_arguments([real_complex_arg],args%value,tree,facts,bindings)
            end select
            if (restricted_array(a)) call answer%reject(data_object)
            select case(check)
            case(sqrt_check,unit_check)
                if (facts(a)%category/=cmplx_type) call check_domain(answer,check,v,tree,a)
            case(log_check,real_unit_check,positive_check,gamma_check)
                call check_domain(answer,check,v,tree,a)
            end select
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
            ! A declaration cannot establish that association status is defined.
            call answer%uncertain(pointer_status)
            if (args%value(2)/=0) call check_target(answer,a,args%value(2),tree,facts,bindings)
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
        case(size_check,lbound_check,ubound_check)
            answer=check_arguments(size_args,args%value,tree,facts,bindings)
            call check_dimension(assumed_size.and.check/=lbound_check)
        case(logical_check,count_check,numeric_check,ordered_check)
            select case(check)
            case(logical_check,count_check)
                answer=check_arguments(logical_args,args%value,tree,facts,bindings)
            case(numeric_check)
                answer=check_arguments(numeric_args,args%value,tree,facts,bindings)
            case(ordered_check)
                answer=check_arguments(ordered_args,args%value,tree,facts,bindings)
            end select
            if (restricted_array(a)) call answer%reject(reduction_shape)
            if (args%dim_or_mask/=0) call answer%uncertain(dim_or_mask)
            call check_dimension(.false.)
            if ((check==numeric_check.or.check==ordered_check).and.args%value(3)/=0) then
                m=operand(tree,args%value(3))
                if (restricted_array(m)) call answer%reject(reduction_shape)
                call answer%conformable(v,tree,facts,bindings,a,m,mask_shape,mask_shape_unknown)
            end if
        case default
            error stop 'Missing intrinsic argument checker'
        end select
    contains
        ! A whole assumed-size array lacks a shape. Assumed-rank and
        ! assumed-type names are restricted to specific inquiries (C715, C840).
        logical function restricted_array(j)
            integer, intent(in) :: j
            restricted_array=tree%nodes(j)%kind==name_node.and. &
                iand(bindings(j)%attributes,ior(is_assumed_size,ior(is_assumed_rank,is_assumed_type)))/=0
        end function

        subroutine check_dimension(exclude_last)
            logical, intent(in) :: exclude_last
            integer :: d,axis
            d=args%value(2)
            if (d==0) then
                if (exclude_last) call answer%reject(assumed_size_dim)
                return
            end if
            ! These three signatures explicitly exclude optional dummy DIM.
            if (check==lbound_check.or.check==ubound_check.or.check==count_check) then
                if (tree%nodes(d)%kind==name_node.and.iand(bindings(d)%attributes,is_optional)/=0) &
                    call answer%reject(dim_optional)
            end if
            if (literal_axis(v,tree,d,axis)) then
                if (axis<1.or.axis>15.or.(rank>=0.and.axis>rank)) call answer%reject(dim_range)
                if (exclude_last.and.axis==rank) call answer%reject(assumed_size_dim)
                if (rank<0) call answer%uncertain(dim_unknown)
            else
                call answer%uncertain(dim_unknown)
            end if
        end subroutine
    end function

    ! Inspect digits without converting the literal to a host real.
    ! The exponent and kind suffix are separate lexical parts.
    subroutine check_domain(answer,check,v,tree,a)
        type(argument_check), intent(inout) :: answer
        integer, intent(in) :: check,a
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        type(lexical_form) :: form
        integer :: sign,t,offset,units
        logical :: point,fraction,zero
        if (.not.signed_literal(v,tree,a,form,sign)) then
            call answer%uncertain(value_domain)
            return
        end if
        if (form%rule/=real_rule.and.form%rule/=integer_rule) then
            call answer%uncertain(value_domain)
            return
        end if
        point=.false.
        fraction=.false.
        units=0
        offset=v%lo(form%body%token)
        do t=offset+form%body%first,offset+form%body%last
            if (v%text(t)=='.') then
                point=.true.
            else if (point) then
                if (v%text(t)/='0') fraction=.true.
            else
                units=min(2,10*units+iachar(v%text(t))-iachar('0'))
            end if
        end do
        zero=units==0.and..not.fraction
        select case(check)
        case(sqrt_check)
            if (sign<0.and..not.zero) call answer%reject(value_domain)
        case(log_check,positive_check)
            if (sign<0.or.zero) call answer%reject(value_domain)
        case(unit_check,real_unit_check)
            if (form%exponent%token/=0.and..not.zero) then
                call answer%uncertain(value_domain)
            else if (units>1.or.(units==1.and.fraction)) then
                call answer%reject(value_domain)
            end if
        case(gamma_check)
            if (zero) then
                call answer%reject(value_domain)
            else if (sign<0) then
                if (form%exponent%token/=0.or.fraction) then
                    call answer%uncertain(value_domain)
                else
                    call answer%reject(value_domain)
                end if
            end if
        end select
    end subroutine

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
            call answer%matching_kind(x,y,target_kind)
        end associate
    end subroutine

end module
