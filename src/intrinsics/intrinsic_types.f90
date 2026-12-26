! Infer characteristics from a resolved procedure and associated arguments.
! An unknown result does not undo the binding or alter the expression tree.
module intrinsic_types
    use expressions, only: array_node,type_spec_node
    use intrinsic_catalog, only: adjust_string, repeat_string, length_result, character_integer, search_result, &
                                  character_result, lexical_result
    use flint_lexical, only: lexical_form, describe_atom, literal_length
    use argument_checks, only: operand
    use array_specs, only: literal_bound
    use declarations, only: span
    use intrinsic_catalog, only: huge_result, reshape_result, ieee_predicate,cobound_result
    use argument_checks, only: array_elements
    use type_facts, only: reference_binding
    use intrinsic_catalog, only: to_double, to_complex, to_logical
    use intrinsic_catalog, only: round_real, round_integer
    use intrinsic_catalog, only: logical_inquiry, absolute_value, real_complex_result, to_real, to_integer, &
        real_result, imaginary_part, complex_result, &
        logical_reduction, trim_string, array_size, bound_result, integer_inquiry, image_number, extremum, contextual, &
        array_shape, count_reduction, numeric_reduction, ordered_reduction
    use intrinsic_arguments, only: argument_map, matched
    use intrinsic_catalog, only: arithmetic_pair, real_pair, double_pair, angle_result
    use expression_results, only: include_rank, elemental_rank
    use type_facts, only: kind_double
    use type_facts, only: type_fact, same_kind, selector
    use type_facts, only: kind_default, kind_unknown
    use expressions, only: expression_tree, name_node, literal_node
    use symbols, only: local_names
    use declared_types, only: unknown, whole, floating, cmplx_type, boolean, string_type, derived
    use semantic_views, only: semantic_source
    implicit none
    private
    public :: intrinsic_result
contains
    function intrinsic_result(rule,args,v,tree,scope,names,facts,base,bindings) result(f)
        type(reference_binding), optional, intent(in) :: bindings(:)
        integer, intent(in) :: rule,scope,base
        type(argument_map), intent(in) :: args
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        type(local_names), intent(in) :: names
        type(type_fact), intent(in) :: facts(:)
        type(type_fact) :: f
        type(lexical_form) :: form
        integer :: j,n,k
        logical :: conflict
        if (args%status/=matched) return
        associate(actual=>args%value)
            select case(rule)
            case(huge_result)
                associate(x=>facts(actual(1)))
                    if (x%category/=whole.and.x%category/=floating) return
                    f=type_fact(x%category,0)
                    call f%copy_kind(x)
                end associate
            case(ieee_predicate)
                f=type_fact(boolean,facts(actual(1))%rank)
                call f%set_kind(kind_default)
            case(reshape_result)
                associate(source=>facts(actual(1)),shape=>facts(actual(2)))
                    f%category=source%category
                    f%char_length=source%char_length
                    f%type_name=source%type_name
                    f%definition=source%definition
                    f%project_definition=source%project_definition
                    call f%copy_kind(source)
                    if (shape%rank/=1.or.shape%category/=whole) return
                    f%rank=array_elements(v,tree,facts,actual(2),bindings)
                    if (f%rank<1.or.f%rank>15) f%rank=-1
                    j=actual(2)
                    if (tree%nodes(j)%kind==array_node.and.f%rank>0) then
                        k=0
                        j=tree%nodes(j)%child
                        do while(j/=0)
                            if (tree%nodes(j)%kind/=type_spec_node) then
                                if (facts(j)%rank/=0) exit
                                k=k+1
                                if (k>f%rank) exit
                                if (facts(j)%integer_value>=0) f%extent(k)=facts(j)%integer_value
                            end if
                            j=tree%nodes(j)%next
                        end do
                    end if
                end associate
            case (contextual)
                return
            case (logical_inquiry)
                f=type_fact(boolean,0)
                call f%set_kind(kind_default)
            case (integer_inquiry)
                f=type_fact(whole,0)
                call f%set_kind(kind_default)
            case (array_shape)
                f=type_fact(whole,1)
                f%extent(1)=facts(actual(1))%rank
                call result_kind(actual(2))
            case (image_number)
                f=image_result(args,facts)
            case (extremum)
                f=extremum_result(tree,base,facts)
            case (array_size,bound_result,cobound_result)
                f=type_fact(whole,0)
                if (rule/=array_size.and.actual(2)==0) then
                    f%rank=1
                    associate(arg=>facts(actual(1)))
                        f%extent(1)=merge(arg%corank,arg%rank,rule==cobound_result)
                    end associate
                end if
                call result_kind(actual(3))
            case (character_result,character_integer,length_result)
                f=type_fact(whole,facts(actual(1))%rank)
                if (rule==length_result) f%rank=0
                if (rule==character_result) then
                    f%category=string_type
                    f%char_length=1
                end if
                call result_kind(actual(2))
            case (search_result,lexical_result)
                f=type_fact(whole,0)
                do k=1,3
                    if (actual(k)==0) cycle
                    call include_rank(f%rank,facts(actual(k))%rank,conflict)
                    if (conflict) then
                        f%rank=-1
                        exit
                    end if
                end do
                if (rule==lexical_result) f%category=boolean
                call result_kind(actual(4))
            case (trim_string,adjust_string,repeat_string)
                associate(arg=>facts(actual(1)))
                    if (arg%category/=unknown.and.arg%category/=string_type) return
                    if (rule/=adjust_string.and.arg%rank>0) return
                    f=type_fact(string_type,0)
                    call f%copy_kind(arg)
                    select case(rule)
                    case(adjust_string)
                        f%rank=arg%rank
                        f%char_length=arg%char_length
                    case(trim_string)
                        j=operand(tree,actual(1))
                        if (arg%char_length==0) f%char_length=0
                        if (tree%nodes(j)%kind==literal_node) then
                            call describe_atom(v%text,v%lo,v%hi,tree%nodes(j)%first,tree%nodes(j)%last,form)
                            f%char_length=literal_length(v%text,v%lo,form,.true.)
                        end if
                    case(repeat_string)
                        j=operand(tree,actual(2))
                        if (literal_bound(v,span(tree%nodes(j)%first,tree%nodes(j)%last),n)) then
                            if (n==0) then
                                f%char_length=0
                            else if (n>0.and.arg%char_length>=0) then
                                if (arg%char_length<=huge(n)/n) f%char_length=n*arg%char_length
                            end if
                        end if
                    end select
                end associate
            case (absolute_value,real_complex_result,real_result,imaginary_part,complex_result)
                associate(arg=>facts(actual(1)))
                    if (arg%category>cmplx_type) return
                    if (rule/=absolute_value.and.arg%category==whole) return
                    if (rule==real_result.and.arg%category==cmplx_type) return
                    if ((rule==imaginary_part.or.rule==complex_result).and.arg%category==floating) return
                    f=type_fact(arg%category,arg%rank)
                    call f%copy_kind(arg)
                    if (rule==real_result.or.rule==imaginary_part) f%category=floating
                    if (rule==complex_result) f%category=cmplx_type
                    if (rule==absolute_value.and.arg%category==cmplx_type) f%category=floating
                end associate
            case (arithmetic_pair,real_pair,double_pair,angle_result)
                associate(arg=>facts(actual(1)))
                    f%rank=elemental_rank(tree,facts,base)
                    select case(rule)
                    case(double_pair)
                        f%category=floating
                        call f%set_kind(kind_double)
                    case(arithmetic_pair)
                        if (arg%category==whole.or.arg%category==floating) then
                            f%category=arg%category
                            call f%copy_kind(arg)
                        end if
                    case default
                        f%category=floating
                        if (rule==angle_result.and.actual(2)==0) then
                            if (arg%category/=floating.and.arg%category/=cmplx_type) then
                                f=type_fact()
                                return
                            end if
                            f%category=arg%category
                        end if
                        call f%copy_kind(arg)
                    end select
                end associate
            case (round_real,round_integer)
                associate(arg=>facts(actual(1)))
                    f=type_fact(merge(floating,whole,rule==round_real),arg%rank)
                    if (rule==round_real.and.actual(2)==0) then
                        if (arg%category==floating) call f%copy_kind(arg)
                    else
                        call result_kind(actual(2))
                    end if
                end associate
            case (to_double)
                f=type_fact(floating,facts(actual(1))%rank)
                call f%set_kind(kind_double)
            case (to_logical)
                f=type_fact(boolean,facts(actual(1))%rank)
                call result_kind(actual(2))
            case (to_complex)
                f=type_fact(cmplx_type,facts(actual(1))%rank)
                if (actual(2)/=0) then
                    block
                        logical :: conflict
                        call include_rank(f%rank,facts(actual(2))%rank,conflict)
                        if (conflict) f%rank=-1
                    end block
                end if
                if (args%unresolved==0) call result_kind(actual(3))
            case (to_real,to_integer)
                associate(arg=>facts(actual(1)))
                    if (arg%category>cmplx_type) return
                    f=type_fact(merge(floating,whole,rule==to_real),arg%rank)
                    call result_kind(actual(2))
                    ! REAL of a complex argument preserves its component
                    ! kind. An unknown argument may itself be complex.
                    if (rule==to_real.and.actual(2)==0) then
                        if (arg%category==cmplx_type.or.(arg%category==unknown.and. &
                            tree%nodes(actual(1))%kind/=literal_node)) then
                            call f%copy_kind(arg)
                        end if
                    end if
                end associate
            case (logical_reduction,count_reduction,numeric_reduction,ordered_reduction)
                associate(arg=>facts(actual(1)))
                    select case(rule)
                    case(count_reduction)
                        f=type_fact(whole,0)
                        call result_kind(actual(3))
                    case(logical_reduction)
                        if (arg%category/=unknown.and.arg%category/=boolean) return
                        if (arg%rank==0) return
                        f=type_fact(boolean,0)
                        call f%copy_kind(arg)
                    case default
                        if (arg%rank==0) return
                        if (rule==numeric_reduction.and.arg%category>cmplx_type) return
                        if (rule==ordered_reduction.and.any(arg%category==[boolean,cmplx_type,derived])) return
                        f=type_fact(arg%category,0)
                        call f%copy_kind(arg)
                        f%char_length=arg%char_length
                    end select
                    if (actual(2)/=0) f%rank=max(-1,arg%rank-1)
                    ! Both alternatives reduce a vector to a scalar.
                    if (args%unresolved/=0.and.arg%rank/=1) f%rank=-1
                    if (f%rank>0.and.f%rank<15.and.actual(2)>0) then
                        k=facts(actual(2))%integer_value
                        if (k>=1.and.k<=arg%rank) then
                            f%extent(:k-1)=arg%extent(:k-1)
                            f%extent(k:f%rank)=arg%extent(k+1:arg%rank)
                        end if
                    end if
                end associate
            end select
        end associate
    contains
        ! KIND specifies a value, not the type of its expression. Keep
        ! simple selectors symbolic, including the scope of a named kind.
        subroutine result_kind(j)
            integer, intent(in) :: j
            character(63) :: key
            if (j==0) then
                call f%set_kind(kind_default)
                return
            end if
            key=''
            associate(n=>tree%nodes(j))
                if (n%kind==name_node.or.(n%kind==literal_node.and.facts(j)%category==whole)) &
                    key=selector(v,v%lo(n%token),v%hi(n%token))
            end associate
            call f%set_selector(key,names%kind_origin(v,scope,key))
            if (facts(j)%inquiry_value>0) f%kind_value=facts(j)%inquiry_value
        end subroutine
    end function

    function image_result(args,facts) result(f)
        type(argument_map), intent(in) :: args
        type(type_fact), intent(in) :: facts(:)
        type(type_fact) :: f

        ! With two positional arguments the second can be DIM or TEAM.
        ! A single scalar derived argument may itself be TEAM.
        associate(actual=>args%value)
            if (actual(1)==0.and.actual(2)/=0) return
            f=type_fact(whole,0)
            call f%set_kind(kind_default)
            if (actual(1)==0) return
            if (actual(2)/=0) then
                if (args%by_name(2).or.actual(3)/=0) return
                select case(facts(actual(2))%category)
                case (whole)
                case (derived)
                    f%rank=1
                case default
                    f%rank=-1
                end select
            else
                f%rank=1
                if (.not.args%by_name(1).and.actual(3)==0) then
                    associate(a=>facts(actual(1)))
                        if (a%rank<=0.and.(a%category==unknown.or.a%category==derived)) f%rank=-1
                    end associate
                end if
            end if
        end associate
    end function

    ! MIN and MAX share characteristics. Scalar actuals broadcast to
    ! array rank. Keyword nodes already carry their value's facts.
    function extremum_result(tree,base,facts) result(f)
        type(expression_tree), intent(in) :: tree
        integer, intent(in) :: base
        type(type_fact), intent(in) :: facts(:)
        type(type_fact) :: f,common
        integer :: j,rank
        logical :: conflict

        rank=0
        j=tree%nodes(base)%next
        do while(j/=0)
            associate(arg=>facts(j))
                if (arg%category/=whole.and.arg%category/=floating.and.arg%category/=string_type) return
                if (common%category==unknown) then
                    common=arg
                else
                    if (common%category/=arg%category) return
                    if (min(common%char_length,arg%char_length)<0) then
                        common%char_length=-1
                    else
                        common%char_length=max(common%char_length,arg%char_length)
                    end if
                    if (.not.same_kind(common,arg)) then
                        call common%set_kind(kind_unknown)
                    end if
                end if
                call include_rank(rank, arg%rank, conflict)
                if (conflict) return
            end associate
            j=tree%nodes(j)%next
        end do
        f=type_fact(common%category,rank)
        call f%copy_kind(common)
        f%char_length=common%char_length
    end function
end module intrinsic_types
