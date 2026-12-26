! Retain target-independent questions in summaries. Evaluation is deferred
! until the caller has checked intrinsic visibility and selected a model.
module kind_queries
    use flint_processor, only: processor_model, decimal_kind
    use semantic_views, only: semantic_source
    use declarations, only: span
    use expressions, only: expression_tree, read_expression, literal_node, reference_node, name_node
    use intrinsic_catalog, only: procedures, forms, intrinsic_id, kind_check, select_int_check, &
        select_logical_check, select_real_check, select_char_check
    use intrinsic_arguments, only: argument_map, match_arguments, matched
    use type_facts, only: selector
    use array_specs, only: literal_bound
    use flint_lexical, only: lexical_form, describe_atom, integer_rule, real_rule, logical_rule, character_rule
    implicit none
    private
    public :: kind_query, read_query, inquiry
    type kind_query
        integer :: id=0, args(3)=0, spelling=0
        character(63) :: name=''
    contains
        procedure :: value
    end type
contains
    function read_query(v,tokens) result(q)
        type(semantic_source), intent(in) :: v
        type(span), intent(in) :: tokens
        type(kind_query) :: q
        type(expression_tree) :: tree
        type(argument_map) :: args
        integer :: t,id,base
        t=tokens%first
        if (t<=0.or.tokens%last<t+3) return
        id=intrinsic_id(selector(v,v%lo(t),v%hi(t)),modeled_only=.true.)
        if (id==0) return
        select case(procedures(id)%check)
        case(kind_check,select_int_check,select_logical_check,select_real_check,select_char_check)
        case default
            return
        end select
        call read_expression(v,tokens,tree)
        if (tree%root==0) return
        if (tree%nodes(tree%root)%kind/=reference_node) return
        base=tree%nodes(tree%root)%child
        if (tree%nodes(base)%kind/=name_node) return
        call match_arguments(forms(procedures(id)%form),v,tree,base,args)
        q=inquiry(v,tree,id,args)
    end function

    function inquiry(v,tree,id,args) result(q)
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        integer, intent(in) :: id
        type(argument_map), intent(in) :: args
        type(kind_query) :: q
        type(lexical_form) :: form
        integer :: j,i,t,a,b
        if (args%status/=matched.or.all(args%value==0)) return
        j=args%value(1)
        select case(procedures(id)%check)
        case(select_int_check,select_logical_check,select_real_check)
            q%args(3)=2
            do i=1,3
                j=args%value(i)
                if (j==0) cycle
                associate(n=>tree%nodes(j))
                    if (.not.literal_bound(v,span(n%first,n%last),q%args(i))) return
                end associate
            end do
        case(select_char_check,kind_check)
            if (j==0) return
            t=tree%nodes(j)%first
            if (tree%nodes(j)%kind==name_node.and.procedures(id)%check==kind_check) then
                q%name=selector(v,v%lo(t),v%hi(t))
                q%id=id
                return
            end if
            if (tree%nodes(j)%kind/=literal_node) return
            call describe_atom(v%text,v%lo,v%hi,t,tree%nodes(j)%last,form)
            if (form%constraint/=0.or.form%extension) return
            if (procedures(id)%check==select_char_check) then
                if (form%rule/=character_rule.or.form%kind_param%token/=0) return
                a=v%lo(t)+1
                b=v%hi(t)-1
                do while(b>a)
                    if (v%text(b-1)/=' ') exit
                    b=b-1
                end do
                q%name=selector(v,a,b)
            else
                q%args(1)=form%rule
                if (form%exponent_letter%token/=0) then
                    if (index('Dd',v%text(v%lo(t)+form%exponent_letter%first))/=0) q%args(2)=1
                end if
                associate(k=>form%kind_param)
                    if (k%token/=0) then
                        q%args(3)=decimal_kind(selector(v,v%lo(k%token)+k%first-1,v%lo(k%token)+k%last))
                        if (q%args(3)==0) return
                    end if
                end associate
            end if
        case default
            return
        end select
        q%id=id
    end function

    integer function value(self,model) result(k)
        class(kind_query), intent(in) :: self
        type(processor_model), intent(in) :: model
        k=0
        if (self%id==0) return
        associate(a=>self%args)
            select case(procedures(self%id)%check)
            case(select_int_check)
                k=model%select_integer(a(1))
            case(select_logical_check)
                k=model%select_logical(a(1))
            case(select_real_check)
                k=model%select_real(a(1),a(2),a(3))
            case(select_char_check)
                k=model%select_character(self%name)
            case(kind_check)
                select case(a(1))
                case(integer_rule)
                    k=model%integer_kind
                case(real_rule)
                    k=merge(model%double_kind,model%real_kind,a(2)==1)
                case(logical_rule)
                    k=model%logical_kind
                case(character_rule)
                    k=model%character_kind
                end select
                if (a(3)>0) k=a(3)
            end select
        end associate
    end function
end module
