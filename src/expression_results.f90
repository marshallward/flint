! Result characteristics computed from child facts. These rules never
! look up declarations or change the syntax tree or reference bindings.
module expression_results
    use flint_processor, only: processor_model
    use expressions, only: expression_tree, type_spec_node, control_node, absent_node, triplet_node, name_node, &
        power, multiply, divide, add, subtract, concat, eq, ne, lt, le, gt, ge, logical_and, logical_or, &
        equivalent, inequivalent
    use type_facts, only: type_fact, same_kind
    use type_facts, only: kind_default, kind_unknown
    use declared_types, only: same_name, unknown, whole, floating, cmplx_type, boolean, string_type, derived
    use semantic_views, only: semantic_source
    implicit none
    private
    public :: sequence_result, conditional_result, elemental_rank, section_result, binary_result, complex_result
    public :: include_rank
contains
    function sequence_result(v,tree,facts,a) result(f)
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        type(type_fact), intent(in) :: facts(:)
        integer, intent(in) :: a
        type(type_fact) :: f
        integer :: j
        f=facts(a)
        f%inquiry_value=0
        f%rank=1
        f%index_token=0
        if (tree%nodes(a)%kind==type_spec_node) return
        j=tree%nodes(a)%next
        do while(j/=0)
            if (tree%nodes(j)%kind==control_node) exit
            if (.not.same_type(v,f,facts(j))) then
                f=type_fact(rank=1)
                return
            end if
            if (.not.same_kind(f,facts(j))) call f%set_kind(kind_unknown)
            j=tree%nodes(j)%next
        end do
    end function

    ! C1004: keep only facts shared by the alternatives. Conditions
    ! never supply a result type, even when they are literal constants.
    function conditional_result(v,tree,facts,test) result(f)
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        type(type_fact), intent(in) :: facts(:)
        integer, intent(in) :: test
        type(type_fact) :: f
        integer :: j,k
        logical :: seen
        seen=.false.
        j=tree%nodes(test)%next
        do
            if (tree%nodes(j)%kind/=absent_node) then
                if (.not.seen) then
                    f=facts(j)
                    f%inquiry_value=0
                    seen=.true.
                else
                    if (.not.same_type(v,f,facts(j))) then
                        f=type_fact()
                        return
                    end if
                    if (.not.same_kind(f,facts(j))) call f%set_kind(kind_unknown)
                    if (f%rank/=facts(j)%rank) f%rank=-1
                end if
            end if
            k=tree%nodes(j)%next
            if (k==0) exit
            j=tree%nodes(k)%next
            if (j==0) j=k
        end do
    end function

    logical function same_type(v,a,b)
        type(semantic_source), intent(in) :: v
        type(type_fact), intent(in) :: a,b
        same_type=a%category==b%category.and.a%project_definition==b%project_definition
        if (.not.same_type.or.a%category/=derived.or.a%project_definition/=0) return
        same_type=a%definition==b%definition
        if (.not.same_type.or.a%definition/=0) return
        same_type=.false.
        if (a%type_name/=0.and.b%type_name/=0) &
            same_type=same_name(v%text,v%lo,v%hi,v%hash,a%type_name,b%type_name)
    end function

    ! A known array determines the result rank even if another actual
    ! is unknown. Two different array ranks are a definite conflict.
    pure subroutine include_rank(rank, actual, conflict)
        integer, intent(inout) :: rank
        integer, intent(in) :: actual
        logical, intent(out) :: conflict

        conflict = rank > 0 .and. actual > 0 .and. rank /= actual
        if (conflict) return
        if (actual > 0) rank = actual
        if (actual < 0 .and. rank == 0) rank = -1
    end subroutine include_rank

    ! Ordinary functions return the declared rank independently of
    ! the actual arguments. For an elemental function the scalar
    ! result is applied at each element of conformable arrays.
    integer function elemental_rank(tree,facts,base) result(rank)
        type(expression_tree), intent(in) :: tree
        type(type_fact), intent(in) :: facts(:)
        integer, intent(in) :: base
        integer :: j
        logical :: conflict
        rank=0
        j=tree%nodes(base)%next
        do while(j/=0)
            call include_rank(rank, facts(j)%rank, conflict)
            if (conflict) then
                rank=-1
                return
            end if
            j=tree%nodes(j)%next
        end do
    end function

    function section_result(tree,facts,base) result(f)
        type(expression_tree), intent(in) :: tree
        type(type_fact), intent(in) :: facts(:)
        integer, intent(in) :: base
        type(type_fact) :: f
        integer :: j,count,rank
        f=facts(base)
        j=tree%nodes(base)%next
        if (f%category==string_type.and.j/=0) then
            if (tree%nodes(j)%kind==triplet_node.and.tree%nodes(j)%next==0) then
                ! A substring following a section retains the section's rank.
                if (f%rank==0.or.tree%nodes(base)%kind/=name_node) return
            end if
        end if
        count=0
        rank=0
        f%rank=-1
        do while(j/=0)
            count=count+1
            if (tree%nodes(j)%kind==triplet_node) then
                rank=rank+1
            else if (facts(j)%category==whole.and.facts(j)%rank>=0.and.facts(j)%rank<=1) then
                rank=rank+facts(j)%rank
            else
                return
            end if
            j=tree%nodes(j)%next
        end do
        if (count>0.and.count==facts(base)%rank) f%rank=rank
    end function

    function binary_result(op,a,b,model) result(f)
        type(processor_model), optional, intent(in) :: model
        integer, intent(in) :: op
        type(type_fact), intent(in) :: a,b
        type(type_fact) :: f
        integer :: x,y,wider
        x=a%category
        y=b%category
        if (x==unknown.or.y==unknown.or.x==derived.or.y==derived) return
        select case(op)
        case (power,multiply,divide,add,subtract)
            if (x>cmplx_type.or.y>cmplx_type) return
            f%category=max(x,y)
            ! Default integer and default real can have different kind
            ! numbers. Choose the noninteger operand before comparing kinds.
            if (x==whole.and.y/=whole) then
                call f%copy_kind(b)
            else if (same_kind(a,b).or.(y==whole.and.(x/=whole.or.op==power))) then
                call f%copy_kind(a)
            else if (x==whole.and.y==whole.and.a%kind_value>0.and.b%kind_value>0) then
                wider=0
                if (present(model)) wider=model%wider_integer(a%kind_value,b%kind_value)
                if (wider==a%kind_value) then
                    call f%copy_kind(a)
                else if (wider==b%kind_value) then
                    call f%copy_kind(b)
                end if
            end if
        case (eq,ne,lt,le,gt,ge)
            if (x==boolean.or.y==boolean) return
            if ((x==string_type).neqv.(y==string_type)) return
            if ((x==cmplx_type.or.y==cmplx_type).and.op/=eq.and.op/=ne) return
            f%category=boolean
            call f%set_kind(kind_default)
        case (concat)
            if (x/=string_type.or.y/=string_type) return
            f%category=string_type
            if (same_kind(a,b)) then
                call f%copy_kind(a)
            end if
        case (logical_and,logical_or,equivalent,inequivalent)
            if (x/=boolean.or.y/=boolean) return
            f%category=boolean
            if (same_kind(a,b)) then
                call f%copy_kind(a)
            end if
        case default
            return
        end select
        if (a%rank<0.or.b%rank<0) return
        if (a%rank==0.or.b%rank==0.or.a%rank==b%rank) f%rank=max(a%rank,b%rank)
    end function

    function complex_result(a,b) result(f)
        type(type_fact), intent(in) :: a,b
        type(type_fact) :: f
        f=type_fact(cmplx_type,0)
        ! Two integer parts imply default real components.
        ! Never order two distinct symbolic real kinds.
        if (a%category==whole.and.b%category==whole) then
            call f%set_kind(kind_default)
        else if (a%category==floating.and.(b%category==whole.or. &
                 (b%category==floating.and.same_kind(a,b)))) then
            call f%copy_kind(a)
        else if (a%category==whole.and.b%category==floating) then
            call f%copy_kind(b)
        end if
    end function
end module expression_results
