! Check associated actuals independently of the result rule. Use dummy
! requirements for individual operands and check relations after matching.
module intrinsic_checks
    use intrinsic_catalog, only: adjust_check, trim_check, repeat_check, length_check, trimmed_check, &
                                 search_check, lexical_check, code_check, char_check, achar_check
    use argument_reasons, only: character_required, character_length
    use type_facts, only: kind_default
    use intrinsic_catalog, only: huge_check, reshape_check
    use argument_checks, only: array_elements
    use array_specs, only: literal_bound
    use declarations, only: span
    use expressions, only: array_node, type_spec_node
    use argument_reasons, only: rank_mismatch, derived_compatibility
    use declared_types, only: string_type
    use flint_processor, only: processor_model
    use intrinsic_catalog, only: select_char_check, select_int_check, select_logical_check, select_real_check
    use expression_requirements, only: require_character
    use argument_reasons, only: argument_reason_label, &
        association, array_required, array_unknown, availability, assumed_size_dim, &
        dim_integer, dim_range, dim_unknown, kind_integer, kind_constant, &
        kind_unknown, optional_dummy, allocatable_required, allocated_rank, pointer_required, &
        target_required, target_rank, target_type, target_kind, pointer_status, &
        intrinsic_type, data_object, source_assumed_size, source_unknown, source_availability, &
        dim_optional, logical_array, numeric_array, ordered_array, mask_logical, &
        mask_unknown, mask_shape, mask_shape_unknown, dim_or_mask, reduction_shape, &
        numeric_required, real_required, complex_required, real_complex_required, value_domain, &
        arithmetic_required, integer_required, type_mismatch, kind_mismatch, shape_mismatch, &
        shape_unknown, default_real, logical_required, complex_with_y, y_or_kind, &
        ordered_required
    use intrinsic_catalog, only: extrema_check
    use expressions, only: keyword_node
    use type_facts, only: kind_explicit
    use intrinsic_catalog, only: conversion_check, cmplx_check, logical_conversion_check
    use intrinsic_catalog, only: rounding_check
    use intrinsic_catalog, only: dim_check, sign_check, remainder_check, hypot_check, atan_check, angle_check, &
                                 nearest_check, scale_check, dprod_check
    use expression_requirements, only: require_integer_real
    use type_facts, only: kind_double
    use intrinsic_catalog, only: abs_check, real_complex_check, real_check, complex_check, sqrt_check, log_check, &
                                 unit_check, real_unit_check, positive_check, gamma_check
    use expression_requirements, only: require_real, require_complex, require_real_complex
    use declared_types, only: cmplx_type
    use argument_checks, only: literal_number, number_evidence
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
    type(dummy_requirement), parameter :: ordered_arg=dummy_requirement(expression_requirement(category=require_ordered), &
        ordered_required,source_unknown,availability=source_availability)
    type(dummy_requirement), parameter :: conversion_arg=dummy_requirement( &
        expression_requirement(category=require_numeric),numeric_required,source_unknown, &
        availability=source_availability,allow_boz=.true.), &
        imaginary_arg=dummy_requirement(expression_requirement(category=require_integer_real), &
        arithmetic_required,source_unknown,availability=source_availability,allow_boz=.true.), &
        logical_arg=dummy_requirement(expression_requirement(category=require_logical), &
        logical_required,source_unknown,availability=source_availability)
    type(dummy_requirement), parameter :: arithmetic_arg=dummy_requirement( &
        expression_requirement(category=require_integer_real),arithmetic_required,source_unknown, &
        availability=source_availability), &
        integer_arg=dummy_requirement(expression_requirement(category=require_integer),integer_required,source_unknown, &
        availability=source_availability), &
        default_arg=dummy_requirement(expression_requirement(category=require_real,default_kind=.true.), &
        default_real,default_real,availability=source_availability)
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
    function check_intrinsic(check,args,v,tree,facts,bindings,base,model,shape_values) result(answer)
        use array_characteristics, only: array_info
        type(array_info), intent(in) :: shape_values
        type(processor_model), intent(in) :: model
        integer, intent(in) :: check,base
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
        ! SELECTED_REAL_KIND permits any nonempty subset, including R
        ! or RADIX alone. There need not be a first operand.
        select case(check)
        case(adjust_check,trim_check,repeat_check,length_check,trimmed_check,search_check,lexical_check, &
             code_check,char_check,achar_check)
            call check_character()
            return
        case(huge_check)
            answer=check_arguments([dummy_requirement(expression_requirement(category=require_integer_real), &
                arithmetic_required,source_unknown)],args%value,tree,facts,bindings)
            return
        case(reshape_check)
            call check_reshape()
            return
        case(select_int_check,select_logical_check,select_real_check)
            if (all(args%value==0)) then
                call answer%reject(association)
            else
                call selection_arguments()
            end if
            return
        case(select_char_check)
            block
                type(dummy_requirement) :: arg
                type(type_fact) :: expected
                arg=dummy_requirement(expression_requirement(category=require_character,rank=require_scalar, &
                    default_kind=model%character_kind==0),type_mismatch,source_unknown)
                answer=check_arguments([arg],args%value,tree,facts,bindings)
                if (model%character_kind>0) then
                    expected%kind_value=model%character_kind
                    call answer%matching_kind(expected,facts(args%value(1)),kind_mismatch,kind_unknown)
                end if
            end block
            return
        end select
        a=operand(tree,args%value(1))
        rank=facts(a)%rank
        ! A typeless BOZ literal has scalar rank but no data type (C7119).
        if (tree%nodes(a)%kind==literal_node.and.rank==0.and.facts(a)%category==unknown.and. &
            .not.any(check==[conversion_check,cmplx_check])) then
            call answer%reject(data_object)
            return
        end if
        assumed_size=tree%nodes(a)%kind==name_node.and.iand(bindings(a)%attributes,is_assumed_size)/=0
        select case(check)
        case(extrema_check)
            call check_extrema()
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
            if (args%unresolved/=0) call answer%uncertain(dim_or_mask)
            call check_dimension(.false.)
            if ((check==numeric_check.or.check==ordered_check).and.args%value(3)/=0) then
                m=operand(tree,args%value(3))
                if (restricted_array(m)) call answer%reject(reduction_shape)
                call answer%conformable(v,tree,facts,bindings,a,m,mask_shape,mask_shape_unknown)
            end if
        case default
            call check_elemental()
        end select
    contains
        subroutine check_character()
            type(dummy_requirement), parameter :: string=dummy_requirement( &
                expression_requirement(category=require_character),character_required,source_unknown, &
                availability=source_availability)
            type(dummy_requirement), parameter :: scalar=dummy_requirement( &
                expression_requirement(category=require_character,rank=require_scalar),character_required, &
                source_unknown,availability=source_availability)
            integer :: x,y,z,n,ascii
            x=args%value(1)
            y=args%value(2)
            z=args%value(3)
            select case(check)
            case(adjust_check)
                answer=check_arguments([string],args%value,tree,facts,bindings)
            case(trim_check)
                answer=check_arguments([scalar],args%value,tree,facts,bindings)
            case(length_check)
                answer=check_arguments([dummy_requirement(expression_requirement(category=require_character), &
                    character_required,source_unknown,allow_assumed_rank=.true.),integer_kind],args%value,tree,facts,bindings)
                if (facts(x)%char_length<0.and.iand(bindings(x)%attributes,ior(is_pointer,is_allocatable))/=0) &
                    call answer%uncertain(source_availability)
            case(trimmed_check,code_check)
                answer=check_arguments([string,integer_kind],args%value,tree,facts,bindings)
                if (check==code_check) then
                    if (facts(x)%char_length<0) call answer%uncertain(character_length)
                    if (facts(x)%char_length>=0.and.facts(x)%char_length/=1) call answer%reject(character_length)
                end if
            case(achar_check,char_check)
                answer=check_arguments([integer_arg,integer_kind],args%value,tree,facts,bindings)
                if (check==char_check) then
                    x=operand(tree,x)
                    if (literal_bound(v,span(tree%nodes(x)%first,tree%nodes(x)%last),n)) then
                        if (n<0) then
                            call answer%reject(value_domain)
                        else if (model%gnu_order.and.y==0) then
                            if (n>255) call answer%reject(value_domain)
                        else if (n>0) then
                            call answer%uncertain(value_domain)
                        end if
                    else
                        call answer%uncertain(value_domain)
                    end if
                end if
            case(repeat_check)
                answer=check_arguments([scalar,dummy_requirement(scalar_integer,integer_required,source_unknown, &
                    availability=source_availability)],args%value,tree,facts,bindings)
                if (literal_axis(v,tree,y,n)) then
                    if (n<0) call answer%reject(value_domain)
                else
                    call answer%uncertain(value_domain)
                end if
            case(search_check,lexical_check)
                answer=check_arguments([string,string,logical_arg,integer_kind],args%value,tree,facts,bindings)
                call answer%matching_kind(facts(x),facts(y),kind_mismatch,kind_unknown)
                call answer%conformable(v,tree,facts,bindings,x,y,shape_mismatch,shape_unknown)
                if (z/=0) then
                    call answer%conformable(v,tree,facts,bindings,x,z,shape_mismatch,shape_unknown)
                    call answer%conformable(v,tree,facts,bindings,y,z,shape_mismatch,shape_unknown)
                end if
                if (check==lexical_check.and.facts(x)%kind_form/=kind_default) then
                    ascii=model%select_character('ascii')
                    n=facts(x)%kind_value
                    if (n==0) then
                        call answer%uncertain(kind_unknown)
                    else if (n/=ascii.and.n/=model%character_kind) then
                        if (min(ascii,model%character_kind)>0) then
                            call answer%reject(kind_mismatch)
                        else
                            call answer%uncertain(kind_unknown)
                        end if
                    end if
                end if
            end select
        end subroutine

        subroutine check_reshape()
            use array_specs, only: sequence_size
            type(dummy_requirement), parameter :: array=dummy_requirement(expression_requirement(rank=require_array), &
                array_required,array_unknown,availability=source_availability)
            type(dummy_requirement), parameter :: vector=dummy_requirement(expression_requirement( &
                category=require_integer,rank=require_array),integer_required,source_unknown,availability=source_availability)
            integer :: source,shape,pad,order,n,j,k,axis,extent,total,available,fill
            logical :: seen(15),known,zero
            answer=check_arguments([array,vector,array,vector],args%value,tree,facts,bindings)
            source=args%value(1)
            shape=operand(tree,args%value(2))
            pad=args%value(3)
            order=args%value(4)
            if (facts(shape)%rank>1) call answer%reject(rank_mismatch)
            n=array_elements(v,tree,facts,shape,bindings)
            if (n==0.or.n>15) call answer%reject(shape_mismatch)
            if (n<0.and.shape_values%rank==1) n=shape_values%count
            if (n<0) call answer%uncertain(shape_unknown)
            fill=0
            if (pad/=0) then
                fill=array_elements(v,tree,facts,pad,bindings)
                associate(x=>facts(source),y=>facts(pad))
                    if (x%category==unknown.or.y%category==unknown) then
                        call answer%uncertain(source_unknown)
                    else if (x%category/=y%category) then
                        call answer%reject(type_mismatch)
                    else if (x%category==derived) then
                        call answer%uncertain(derived_compatibility)
                    else
                        call answer%matching_kind(x,y,kind_mismatch,kind_unknown)
                        if (x%category==string_type) then
                            if (min(x%char_length,y%char_length)<0) then
                                call answer%uncertain(character_length)
                            else if (x%char_length/=y%char_length) then
                                call answer%reject(character_length)
                            end if
                        end if
                    end if
                end associate
            end if
            if (order/=0) then
                order=operand(tree,order)
                if (facts(order)%rank>1) call answer%reject(rank_mismatch)
                k=array_elements(v,tree,facts,order,bindings)
                if (k>=0.and.n>=0.and.k/=n) call answer%reject(shape_mismatch)
                if (tree%nodes(order)%kind/=array_node.or.k<0) then
                    call answer%uncertain(shape_unknown)
                else
                    seen=.false.
                    j=tree%nodes(order)%child
                    do while(j/=0)
                        if (tree%nodes(j)%kind/=type_spec_node) then
                            if (.not.literal_axis(v,tree,j,axis)) then
                                call answer%uncertain(shape_unknown)
                            else if (axis<1.or.axis>15.or.axis>k) then
                                call answer%reject(value_domain)
                            else
                                if (seen(axis)) call answer%reject(value_domain)
                                seen(axis)=.true.
                            end if
                        end if
                        j=tree%nodes(j)%next
                    end do
                end if
            end if
            if (shape_values%rank==1.and.shape_values%count>0) then
                associate(dims=>shape_values%value(:shape_values%count))
                    if (any(dims<0)) then
                        call answer%reject(value_domain)
                        return
                    end if
                    if (any(dims==0).or.fill>0) return
                    total=sequence_size(size(dims),dims,shape_values%lower)
                end associate
                known=total>=0
                zero=.false.
            else
                if (tree%nodes(shape)%kind/=array_node) then
                    call answer%uncertain(shape_unknown)
                    return
                end if
                total=1
                known=.true.
                zero=.false.
                j=tree%nodes(shape)%child
                do while(j/=0)
                    associate(node=>tree%nodes(j))
                        if (node%kind/=type_spec_node) then
                            if (.not.literal_bound(v,span(node%first,node%last),extent)) then
                                known=.false.
                            else if (extent<0) then
                                call answer%reject(value_domain)
                            else if (extent==0) then
                                zero=.true.
                            else if (total>huge(total)/extent) then
                                known=.false.
                            else
                                total=total*extent
                            end if
                        end if
                        j=node%next
                    end associate
                end do
            end if
            if (.not.known) call answer%uncertain(shape_unknown)
            if (zero.or..not.known.or.fill>0) return
            available=array_elements(v,tree,facts,source,bindings)
            if (available>=total) return
            if (available<0.or.fill<0) then
                call answer%uncertain(shape_unknown)
            else
                call answer%reject(shape_mismatch)
            end if
        end subroutine

        subroutine selection_arguments()
            type(dummy_requirement), parameter :: arg=dummy_requirement(scalar_integer,kind_integer,source_unknown)
            answer=check_arguments([arg,arg,arg],args%value,tree,facts,bindings)
        end subroutine

        ! A1 and A2 are required, but any number of further arguments
        ! can follow. Keep independent witnesses for type, kind and shape
        ! so a missing first operand fact cannot hide later conflicts.
        subroutine check_extrema()
            integer :: j,k,category,kind_source,array_source
            category=unknown
            kind_source=0
            array_source=0
            j=tree%nodes(base)%next
            do while(j/=0)
                k=j
                if (tree%nodes(k)%kind==keyword_node) k=tree%nodes(k)%child
                k=operand(tree,k)
                if (restricted_array(k).or.(tree%nodes(k)%kind==literal_node.and.facts(k)%category==unknown)) &
                    call answer%reject(data_object)
                call answer%apply(ordered_arg,tree%nodes(k)%kind,facts(k),bindings(k))
                associate(f=>facts(k))
                    if (category==unknown) category=f%category
                    if (f%category/=unknown.and.f%category/=category) call answer%reject(type_mismatch)
                    if (kind_source/=0) call answer%matching_kind(facts(kind_source),f,kind_mismatch,kind_unknown)
                    if (kind_source==0.or.(f%kind_form==kind_explicit.and.verify(trim(f%kind),'0123456789')==0)) &
                        kind_source=k
                    if (f%rank<0) call answer%uncertain(shape_unknown)
                    if (f%rank>0) then
                        if (array_source/=0) call answer%conformable(v,tree,facts,bindings,array_source,k, &
                            shape_mismatch,shape_unknown)
                        array_source=k
                    end if
                end associate
                j=tree%nodes(j)%next
            end do
        end subroutine

        ! Select a signature first. Only data operands participate in
        ! scalar expansion: a KIND selector never contributes a dimension.
        subroutine check_elemental()
            integer :: b
            type(dummy_requirement) :: required_real
            type(type_fact) :: default_type
            type(literal_number) :: x,y
            b=0
            select case(check)
            case(logical_conversion_check)
                answer=check_arguments([logical_arg,integer_kind],args%value,tree,facts,bindings)
            case(conversion_check)
                answer=check_arguments([conversion_arg,integer_kind],args%value,tree,facts,bindings)
            case(cmplx_check)
                answer=check_arguments([conversion_arg,imaginary_arg,integer_kind],args%value,tree,facts,bindings)
                if (args%unresolved/=0) call answer%uncertain(y_or_kind)
                b=args%value(2)
            case(rounding_check)
                answer=check_arguments([real_arg,integer_kind],args%value,tree,facts,bindings)
            case(abs_check)
                answer=check_arguments([numeric_arg],args%value,tree,facts,bindings)
            case(complex_check)
                answer=check_arguments([complex_arg],args%value,tree,facts,bindings)
            case(real_check,real_unit_check,positive_check,gamma_check)
                answer=check_arguments([real_arg],args%value,tree,facts,bindings)
            case(real_complex_check,sqrt_check,log_check,unit_check)
                answer=check_arguments([real_complex_arg],args%value,tree,facts,bindings)
            case(dim_check,sign_check,remainder_check)
                answer=check_arguments([arithmetic_arg,arithmetic_arg],args%value,tree,facts,bindings)
                b=args%value(2)
            case(dprod_check)
                required_real=default_arg
                if (model%real_kind>0) required_real%expected%default_kind=.false.
                answer=check_arguments([required_real,required_real],args%value,tree,facts,bindings)
                b=args%value(2)
            case(scale_check)
                answer=check_arguments([real_arg,integer_arg],args%value,tree,facts,bindings)
                b=args%value(2)
            case(atan_check,angle_check,hypot_check,nearest_check)
                b=args%value(2)
                if (check==atan_check.and.b==0) then
                    answer=check_arguments([real_complex_arg],args%value,tree,facts,bindings)
                else
                    answer=check_arguments([real_arg,real_arg],args%value,tree,facts,bindings)
                end if
            case default
                error stop 'Missing intrinsic argument checker'
            end select
            if (restricted_array(a)) call answer%reject(data_object)
            if (b==0) then
                select case(check)
                case(sqrt_check,unit_check)
                    if (facts(a)%category/=cmplx_type) call check_domain(answer,check,v,tree,a)
                case(log_check,real_unit_check,positive_check,gamma_check)
                    call check_domain(answer,check,v,tree,a)
                end select
                return
            end if
            b=operand(tree,b)
            if (restricted_array(b)) call answer%reject(data_object)
            select case(check)
            case(cmplx_check)
                if (facts(a)%category==cmplx_type) call answer%reject(complex_with_y)
            case(dim_check,sign_check,remainder_check)
                if (facts(a)%category/=unknown.and.facts(b)%category/=unknown.and. &
                    facts(a)%category/=facts(b)%category) call answer%reject(type_mismatch)
            case(dprod_check)
                if (model%real_kind>0) then
                    default_type%kind_value=model%real_kind
                    call answer%matching_kind(default_type,facts(a),default_real)
                    call answer%matching_kind(default_type,facts(b),default_real)
                else if (facts(a)%kind_form==kind_double.or.facts(b)%kind_form==kind_double) then
                    call answer%reject(default_real)
                end if
            end select
            call answer%conformable(v,tree,facts,bindings,a,b,shape_mismatch,shape_unknown)
            select case(check)
            case(dim_check,remainder_check,atan_check,angle_check,hypot_check)
                call answer%matching_kind(facts(a),facts(b),kind_mismatch,kind_unknown)
            end select
            select case(check)
            case(remainder_check,nearest_check)
                y=number_evidence(v,tree,b)
                if (.not.y%known) call answer%uncertain(value_domain)
                if (y%zero) call answer%reject(value_domain)
            case(atan_check,angle_check)
                x=number_evidence(v,tree,a)
                y=number_evidence(v,tree,b)
                if (x%zero.and.y%zero) call answer%reject(value_domain)
                if ((x%zero.or..not.x%known).and.(y%zero.or..not.y%known)) call answer%uncertain(value_domain)
            end select
        end subroutine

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

    subroutine check_domain(answer,check,v,tree,a)
        type(argument_check), intent(inout) :: answer
        integer, intent(in) :: check,a
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        type(literal_number) :: n
        n=number_evidence(v,tree,a)
        if (.not.n%known) then
            call answer%uncertain(value_domain)
            return
        end if
        select case(check)
        case(sqrt_check)
            if (n%negative) call answer%reject(value_domain)
        case(log_check,positive_check)
            if (n%negative.or.n%zero) call answer%reject(value_domain)
        case(unit_check,real_unit_check)
            if (n%exponent.and..not.n%zero) then
                call answer%uncertain(value_domain)
            else if (n%units>1.or.(n%units==1.and.n%fraction)) then
                call answer%reject(value_domain)
            end if
        case(gamma_check)
            if (n%zero) then
                call answer%reject(value_domain)
            else if (n%negative) then
                if (n%exponent.or.n%fraction) then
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
