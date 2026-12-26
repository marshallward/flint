! Result characteristics computed from child facts. These rules never
! look up declarations or change the syntax tree or reference bindings.
module expression_results
    use array_values, only: unknown_bound,integer_operation
    use array_specs, only: literal_bound
    use declarations, only: span
    use flint_processor, only: processor_model
    use expressions, only: expression_tree, type_spec_node, control_node, absent_node, triplet_node, name_node, array_node, &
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
    public :: section_span,section_spans,same_span
    ! Compare the endpoint difference and the stride expression. Equal
    ! runtime strides imply equal trip counts for every legal nonzero value.
    type section_span
        integer :: origin(3)=0,difference=0,stride=0
    end type
contains
    pure logical function same_span(a,b)
        type(section_span), intent(in) :: a,b
        same_span=(a%stride/=0.or.a%origin(3)/=0).and.a%stride==b%stride.and. &
            a%difference==b%difference.and.all(a%origin==b%origin)
    end function

    subroutine endpoints(tree,facts,base,node,axis,x,origin)
        type(expression_tree), intent(in) :: tree
        type(type_fact), intent(in) :: facts(:)
        integer, intent(in) :: base,node,axis
        integer, intent(out) :: x(3),origin(3)
        integer :: lo,n,p,slot
        lo=facts(base)%lower(axis)
        n=facts(base)%extent(axis)
        x=[lo,unknown_bound,1]
        origin=0
        if (lo/=unknown_bound.and.n>=0) x(2)=lo+n-1
        p=tree%nodes(node)%child
        do while(p/=0)
            slot=tree%nodes(p)%slot
            if (slot<1.or.slot>3) then
                x=unknown_bound
                return
            end if
            x(slot)=facts(p)%integer_value
            if (facts(p)%relative_to/=0) then
                origin(slot)=facts(p)%relative_to
                x(slot)=facts(p)%displacement
            end if
            p=tree%nodes(p)%next
        end do
    end subroutine

    subroutine section_spans(tree,facts,j,spans)
        use expressions, only: reference_node
        type(expression_tree), intent(in) :: tree
        type(type_fact), intent(in) :: facts(:)
        integer, intent(in) :: j
        type(section_span), intent(out) :: spans(:)
        integer :: base,p,axis,out,x(3),origin(3)
        if (tree%nodes(j)%kind/=reference_node) return
        base=tree%nodes(j)%child
        if (facts(base)%rank<1.or.facts(base)%rank>15) return
        p=tree%nodes(base)%next
        axis=0
        out=0
        do while(p/=0)
            axis=axis+1
            if (axis>facts(base)%rank.or.out>=size(spans)) return
            if (tree%nodes(p)%kind==triplet_node) then
                out=out+1
                call endpoints(tree,facts,base,p,axis,x,origin)
                if (all(x/=unknown_bound).and.any(origin/=0)) spans(out)=section_span(origin,x(2)-x(1),x(3))
            else if (facts(p)%rank==1) then
                out=out+1
            end if
            p=tree%nodes(p)%next
        end do
    end subroutine

    function sequence_result(v,tree,facts,a) result(f)
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        type(type_fact), intent(in) :: facts(:)
        integer, intent(in) :: a
        type(type_fact) :: f
        integer :: j
        f=facts(a)
        f%integer_value=unknown_bound
        f%extent=-1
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
            if (f%char_length/=facts(j)%char_length) f%char_length=-1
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
                    if (f%integer_value/=facts(j)%integer_value) f%integer_value=unknown_bound
                    where(f%extent/=facts(j)%extent) f%extent=-1
                    if (f%char_length/=facts(j)%char_length) f%char_length=-1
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

    function section_result(v,tree,facts,base) result(f)
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        type(type_fact), intent(in) :: facts(:)
        integer, intent(in) :: base
        type(type_fact) :: f
        integer :: j,count,rank,k
        f=facts(base)
        j=tree%nodes(base)%next
        if (f%category==string_type.and.j/=0) then
            if (tree%nodes(j)%kind==triplet_node.and.tree%nodes(j)%next==0) then
                ! A substring following a section retains the section's rank.
                if (f%rank==0.or.tree%nodes(base)%kind/=name_node) then
                    f%char_length=substring_length(v,tree,j,facts(base)%char_length)
                    return
                end if
            end if
        end if
        count=0
        rank=0
        f%rank=-1
        f%extent=-1
        do while(j/=0)
            count=count+1
            if (count>15) return
            if (tree%nodes(j)%kind==triplet_node) then
                rank=rank+1
                call triplet(j,count,rank)
            else if (facts(j)%category==whole.and.facts(j)%rank>=0.and.facts(j)%rank<=1) then
                rank=rank+facts(j)%rank
                if (facts(j)%rank==1) then
                    f%extent(rank)=facts(j)%extent(1)
                    if (tree%nodes(j)%kind==array_node) then
                        k=tree%nodes(j)%child
                        do while(k/=0)
                            call check_index(count,facts(k)%integer_value)
                            k=tree%nodes(k)%next
                        end do
                    end if
                end if
            else
                return
            end if
            j=tree%nodes(j)%next
        end do
        if (count>0.and.count==facts(base)%rank) f%rank=rank
    contains
        subroutine check_index(axis,index)
            integer, intent(in) :: axis,index
            integer :: lo,n
            lo=facts(base)%lower(axis)
            n=facts(base)%extent(axis)
            if (index==unknown_bound.or.lo==unknown_bound.or.n<0) return
            if (index<lo.or.index>=lo+n) f%invalid_section=.true.
        end subroutine

        ! 9.5.3.4.2: the omitted endpoints are the declared lower
        ! and upper bounds even for a negative stride.
        subroutine triplet(node,axis,out)
            integer, intent(in) :: node,axis,out
            integer :: x(3),step,lo,n,last,origin(3)
            lo=facts(base)%lower(axis)
            n=facts(base)%extent(axis)
            call endpoints(tree,facts,base,node,axis,x,origin)
            if (origin(3)/=0) then
                if (origin(1)==origin(2).and.x(1)==x(2).and.x(1)/=unknown_bound) then
                    f%extent(out)=1
                    if (origin(1)==0) call check_index(axis,x(1))
                end if
                return
            end if
            step=x(3)
            if (step==0) then
                f%invalid_section=.true.
                return
            end if
            ! A common unknown origin cancels in the trip count. It
            ! supplies no evidence that the selected positions are legal.
            if (origin(1)/=origin(2)) return
            if (origin(1)/=0) lo=unknown_bound
            if (any(x==unknown_bound)) return
            if ((step>0.and.x(2)<x(1)).or.(step<0.and.x(2)>x(1))) then
                f%extent(out)=0
                return
            end if
            f%extent(out)=1+(x(2)-x(1))/step
            last=x(1)+(f%extent(out)-1)*step
            if (lo==unknown_bound.or.n<0) return
            if (min(x(1),last)<lo.or.max(x(1),last)>=lo+n) f%invalid_section=.true.
        end subroutine
    end function

    integer function substring_length(v,tree,triplet,length) result(n)
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        integer, intent(in) :: triplet,length
        integer :: bounds(2),j
        n=-1
        bounds=[1,length]
        j=tree%nodes(triplet)%child
        do while(j/=0)
            associate(node=>tree%nodes(j))
                if (node%slot<1.or.node%slot>2) return
                if (.not.literal_bound(v,span(node%first,node%last),bounds(node%slot))) return
                j=node%next
            end associate
        end do
        if (bounds(1)<1.or.bounds(2)<0) return
        n=max(0,bounds(2)-bounds(1)+1)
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
            if (min(a%char_length,b%char_length)>=0) then
                if (a%char_length<=huge(0)-b%char_length) f%char_length=a%char_length+b%char_length
            end if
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
        if (f%rank==0.and.f%category==whole) then
            f%integer_value=integer_operation(op,a%integer_value,b%integer_value)
            if ((op==add.or.op==subtract).and.a%relative_to/=0) then
                f%displacement=integer_operation(op,a%displacement,b%integer_value)
                if (f%displacement/=unknown_bound) f%relative_to=a%relative_to
            else if (op==add.and.b%relative_to/=0) then
                f%displacement=integer_operation(op,a%integer_value,b%displacement)
                if (f%displacement/=unknown_bound) f%relative_to=b%relative_to
            end if
        end if
        if (a%rank==0) then
            f%extent=b%extent
        else if (b%rank==0) then
            f%extent=a%extent
        else
            f%shape_conflict=a%rank/=b%rank.or.any(a%extent>=0.and.b%extent>=0.and.a%extent/=b%extent)
            where(a%extent==b%extent) f%extent=a%extent
        end if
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
