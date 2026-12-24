! Infer characteristics from a resolved procedure and associated arguments.
! An unknown result does not undo the binding or alter the expression tree.
module intrinsic_types
    use intrinsic_catalog, only: logical_inquiry, absolute_value, square_root, to_real, to_integer, &
        logical_reduction, trim_string, array_size, cobound, integer_inquiry, image_number, extremum, contextual
    use intrinsic_arguments, only: argument_map, matched
    use type_facts, only: type_fact, same_kind, selector
    use expressions, only: expression_tree, name_node, literal_node
    use symbols, only: local_names, unknown, whole, floating, cmplx_type, boolean, string_type, derived
    use semantic_views, only: semantic_source
    implicit none
    private
    public :: intrinsic_result
contains
    function intrinsic_result(rule,args,v,tree,scope,names,facts,base) result(f)
        integer, intent(in) :: rule,scope,base
        type(argument_map), intent(in) :: args
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        type(local_names), intent(in) :: names
        type(type_fact), intent(in) :: facts(:)
        type(type_fact) :: f

        if (args%status/=matched) return
        associate(actual=>args%value)
            select case(rule)
            case (contextual)
                return
            case (logical_inquiry)
                f=type_fact(boolean,0,kind='default')
            case (integer_inquiry)
                f=type_fact(whole,0,kind='default')
            case (image_number)
                f=image_result(args,facts)
            case (extremum)
                f=extremum_result(tree,base,facts)
            case (array_size,cobound)
                f=type_fact(whole,0)
                if (rule==cobound.and.actual(2)==0) f%rank=1
                call result_kind(actual(3))
            case (trim_string)
                associate(arg=>facts(actual(1)))
                    if (arg%category/=unknown.and.arg%category/=string_type) return
                    if (arg%rank>0) return
                    f=type_fact(string_type,0,kind=arg%kind,kind_owner=arg%kind_owner)
                end associate
            case (absolute_value,square_root)
                associate(arg=>facts(actual(1)))
                    if (arg%category>cmplx_type) return
                    if (rule==square_root.and.arg%category==whole) return
                    f=type_fact(arg%category,arg%rank,kind=arg%kind,kind_owner=arg%kind_owner)
                    if (rule==absolute_value.and.arg%category==cmplx_type) f%category=floating
                end associate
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
                            f%kind=arg%kind
                            f%kind_owner=arg%kind_owner
                        end if
                    end if
                end associate
            case (logical_reduction)
                associate(arg=>facts(actual(1)))
                    if (arg%category/=unknown.and.arg%category/=boolean) return
                    if (arg%rank==0) return
                    f=type_fact(boolean,0,kind=arg%kind,kind_owner=arg%kind_owner)
                    if (actual(2)/=0) f%rank=max(-1,arg%rank-1)
                end associate
            end select
        end associate
    contains
        ! KIND specifies a value, not the type of its expression. Keep
        ! simple selectors symbolic, including the scope of a named kind.
        subroutine result_kind(j)
            integer, intent(in) :: j
            f%kind='default'
            if (j==0) return
            f%kind=''
            associate(n=>tree%nodes(j))
                if (n%kind==name_node.or.(n%kind==literal_node.and.facts(j)%category==whole)) &
                    f%kind=selector(v,v%lo(n%token),v%hi(n%token))
            end associate
            f%kind_owner=names%kind_origin(v,scope,f%kind)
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
            f=type_fact(whole,0,kind='default')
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
        logical :: unknown_rank

        unknown_rank=.false.
        rank=0
        j=tree%nodes(base)%next
        do while(j/=0)
            associate(arg=>facts(j))
                if (arg%category/=whole.and.arg%category/=floating.and.arg%category/=string_type) return
                if (common%category==unknown) then
                    common=arg
                else
                    if (common%category/=arg%category) return
                    if (.not.same_kind(common,arg)) then
                        common%kind=''
                        common%kind_owner=0
                    end if
                end if
                if (arg%rank<0) unknown_rank=.true.
                if (arg%rank>0) then
                    if (rank>0.and.rank/=arg%rank) return
                    rank=arg%rank
                end if
            end associate
            j=tree%nodes(j)%next
        end do
        if (rank==0.and.unknown_rank) rank=-1
        f=type_fact(common%category,rank,kind=common%kind,kind_owner=common%kind_owner)
    end function
end module intrinsic_types
