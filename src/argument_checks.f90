! Requirements on a single associated actual. No procedure catalogue,
! source-name lookup or particular argument ordering is needed here.
module argument_checks
    use expressions, only: control_node,implied_do_node
    use array_values, only: unknown_bound
    use expression_results, only: section_span,section_spans,same_span
    use iso_fortran_env, only: int8, int16
    use type_facts, only: type_fact, reference_binding, arguments_valid, arguments_invalid, arguments_unknown, &
                          kind_explicit, kind_unknown, same_kind
    use expressions, only: expression_tree, name_node, literal_node, group_node, component_node, positive, negative, &
                           reference_node, array_node, complex_node
    use expressions, only: type_spec_node, logical_not, power, multiply, divide, add, subtract, concat, &
                           eq, ne, lt, le, gt, ge, logical_and, logical_or, equivalent, inequivalent
    use array_specs, only: literal_extents, element_count,sequence_size
    use declared_types, only: same_name, unknown
    use binding_maps, only: data_binding, intrinsic_binding
    use flint_lexical, only: lexical_form, describe_atom, integer_rule, real_rule
    use semantic_views, only: semantic_source
    use declared_types, only: attributes_known, is_constant, is_pointer, is_allocatable, is_optional, is_assumed_rank
    use expression_requirements, only: expression_requirement, requirement_unknown, requirement_conflict, &
                                       require_any, require_array
    implicit none
    private
    public :: argument_check, dummy_requirement, literal_axis, operand, check_arguments, literal_number, number_evidence
    public :: constructor_size, array_elements, shape_operand, expression_extents
    type literal_number
        logical :: known=.false.,zero=.false.,negative=.false.,fraction=.false.,exponent=.false.
        integer :: units=0
    end type
    type dummy_requirement
        type(expression_requirement) :: expected
        ! Reason codes are supplied by the signature. A zero availability
        ! code means the argument need not be allocated/present/associated.
        integer :: conflict, missing
        integer(int16) :: required=0
        integer :: attribute_conflict=0, availability=0
        logical :: allow_assumed_rank=.false., name_only=.false., allow_boz=.false.
    end type
    type argument_check
        integer(int8) :: status=arguments_valid, reason=0
    contains
        procedure :: apply
        procedure :: check_operand
        procedure :: reject
        procedure :: uncertain
        procedure :: conformable
        procedure :: matching_kind
    end type
contains
    ! The caller associates actuals and checks required slots first.
    ! Absent optional arguments have node zero. A generic candidate can
    ! use this same comparison without an intrinsic identity or form.
    function check_arguments(rules,actuals,tree,facts,bindings) result(answer)
        type(dummy_requirement), intent(in) :: rules(:)
        integer, intent(in) :: actuals(:)
        type(expression_tree), intent(in) :: tree
        type(type_fact), intent(in) :: facts(:)
        type(reference_binding), intent(in) :: bindings(:)
        type(argument_check) :: answer
        integer :: i
        do i=1,size(rules)
            if (actuals(i)==0) cycle
            call answer%check_operand(rules(i),actuals(i),tree,facts,bindings)
        end do
    end function

    subroutine check_operand(self,rule,actual,tree,facts,bindings)
        class(argument_check), intent(inout) :: self
        type(dummy_requirement), intent(in) :: rule
        integer, intent(in) :: actual
        type(expression_tree), intent(in) :: tree
        type(type_fact), intent(in) :: facts(:)
        type(reference_binding), intent(in) :: bindings(:)
        integer :: j
        ! Grouping preserves a value, but (x) is not the name x or
        ! an allocatable/pointer designator.
        if (rule%name_only.and.tree%nodes(actual)%kind/=name_node) then
            call self%reject(rule%conflict)
            return
        end if
        if (iand(rule%required,ior(is_pointer,is_allocatable))/=0) then
            select case(tree%nodes(actual)%kind)
            case(name_node,component_node,reference_node)
            case default
                call self%reject(rule%conflict)
                return
            end select
        end if
        j=operand(tree,actual)
        if (tree%nodes(j)%kind==literal_node.and.facts(j)%rank==0.and.facts(j)%category==unknown) then
            if (.not.rule%allow_boz.or.j/=actual) call self%reject(rule%conflict)
        else
            call self%apply(rule,tree%nodes(j)%kind,facts(j),bindings(j))
        end if
    end subroutine

    ! Keep the first contradiction even if earlier evidence was incomplete.
    subroutine uncertain(self,code)
        class(argument_check), intent(inout) :: self
        integer, intent(in) :: code
        if (self%status/=arguments_valid) return
        self%status=arguments_unknown
        self%reason=int(code,int8)
    end subroutine

    subroutine reject(self,code)
        class(argument_check), intent(inout) :: self
        integer, intent(in) :: code
        if (self%status==arguments_invalid) return
        self%status=arguments_invalid
        self%reason=int(code,int8)
    end subroutine

    subroutine apply(self,rule,kind,fact,binding)
        class(argument_check), intent(inout) :: self
        type(dummy_requirement), intent(in) :: rule
        integer, intent(in) :: kind
        type(type_fact), intent(in) :: fact
        type(reference_binding), intent(in) :: binding
        integer(int16), parameter :: dynamic=ior(is_pointer,ior(is_allocatable,is_optional))
        integer(int16) :: flags,required
        integer :: conflict
        ! Attributes of an array declaration do not generally apply to
        ! an element, a section, or the result of a function reference.
        flags=0
        select case(kind)
        case(name_node,component_node)
            flags=binding%attributes
        case(reference_node)
            if (binding%kind==intrinsic_binding) flags=binding%attributes
            if (iand(rule%required,ior(is_pointer,is_allocatable))/=0) then
                if (binding%kind==data_binding.or.iand(binding%attributes,attributes_known)/=0) flags=attributes_known
            end if
        end select
        if (rule%expected%category/=require_any.or.rule%expected%rank/=require_any) then
            select case(rule%expected%assess(fact))
            case(requirement_conflict)
                call self%reject(rule%conflict)
            case(requirement_unknown)
                if (.not.(rule%allow_assumed_rank.and.rule%expected%rank==require_array.and. &
                    rule%expected%category==require_any.and.iand(flags,is_assumed_rank)/=0)) call self%uncertain(rule%missing)
            end select
        end if
        if (rule%availability/=0.and.(kind==name_node.or.kind==component_node)) then
            if (iand(flags,dynamic)/=0) call self%uncertain(rule%availability)
            if (iand(flags,ior(attributes_known,is_constant))==0) call self%uncertain(rule%missing)
        end if
        required=rule%required
        if (rule%expected%constant) required=ior(required,is_constant)
        if (kind==literal_node.or.kind==complex_node) flags=ior(attributes_known,is_constant)
        if (kind==array_node.and.iand(required,is_constant)==0) flags=attributes_known
        if (iand(flags,required)==required) return
        conflict=merge(rule%attribute_conflict,rule%conflict,rule%attribute_conflict/=0)
        if (iand(flags,attributes_known)/=0) then
            call self%reject(conflict)
        else
            call self%uncertain(rule%missing)
        end if
    end subroutine

    integer function operand(tree,j) result(i)
        type(expression_tree), intent(in) :: tree
        integer, intent(in) :: j
        i=j
        do while (tree%nodes(i)%kind==group_node)
            i=tree%nodes(i)%child
        end do
    end function

    ! Scalar expansion is allowed. Otherwise all corresponding extents
    ! must agree; a known mismatch takes precedence over an unknown axis.
    subroutine conformable(self,v,tree,facts,bindings,left,right,conflict,missing)
        class(argument_check), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        type(type_fact), intent(in) :: facts(:)
        type(reference_binding), intent(in) :: bindings(:)
        integer, intent(in) :: left,right,conflict,missing
        integer :: n,a,b,i,x(15),y(15)
        type(section_span) :: first(15),second(15)
        n=facts(left)%rank
        if (n==0.or.facts(right)%rank==0) return
        if (n<0.or.facts(right)%rank<0) then
            call self%uncertain(missing)
            return
        end if
        if (n/=facts(right)%rank.or.n>size(x)) then
            call self%reject(conflict)
            return
        end if
        a=shape_operand(tree,facts,left)
        b=shape_operand(tree,facts,right)
        ! For example, SUM(a, a>0) needs no values of a's bounds.
        if (tree%nodes(a)%kind==name_node.and.tree%nodes(b)%kind==name_node) then
            if (bindings(a)%declared_shape%first/=0.and. &
                bindings(a)%declared_shape%first==bindings(b)%declared_shape%first) then
                if (same_name(v%text,v%lo,v%hi,v%hash,tree%nodes(a)%token,tree%nodes(b)%token)) return
            end if
        end if
        call expression_extents(v,tree,facts,bindings,a,x(:n),first(:n))
        call expression_extents(v,tree,facts,bindings,b,y(:n),second(:n))
        do i=1,n
            if (x(i)<0.or.y(i)<0) then
                if (same_span(first(i),second(i))) cycle
                call self%uncertain(missing)
            else if (x(i)/=y(i)) then
                call self%reject(conflict)
                return
            end if
        end do
    end subroutine

    integer function shape_operand(tree,facts,root) result(j)
        type(expression_tree), intent(in) :: tree
        type(type_fact), intent(in) :: facts(:)
        integer, intent(in) :: root
        integer :: l,r,n
        n=facts(root)%rank
        j=root
        do
            l=tree%nodes(j)%child
            select case(tree%nodes(j)%kind)
            case(group_node,positive,negative,logical_not)
                j=l
            case(power,multiply,divide,add,subtract,concat,eq,ne,lt,le,gt,ge,logical_and,logical_or,equivalent,inequivalent)
                r=tree%nodes(l)%next
                if (facts(l)%rank==n.and.facts(r)%rank==0) then
                    j=l
                else if (facts(r)%rank==n.and.facts(l)%rank==0) then
                    j=r
                else
                    return
                end if
            case default
                return
            end select
        end do
    end function

    subroutine expression_extents(v,tree,facts,bindings,j,values,spans)
        type(section_span), optional, intent(out) :: spans(:)
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        type(type_fact), intent(in) :: facts(:)
        type(reference_binding), intent(in) :: bindings(:)
        integer, intent(in) :: j
        integer, intent(out) :: values(:)
        values=-1
        if (size(values)>15) return
        if (present(spans)) then
            if (any(facts(j)%extent(:size(values))<0)) call section_spans(tree,facts,j,spans)
        end if
        if (any(facts(j)%extent(:size(values))>=0)) then
            values=facts(j)%extent(:size(values))
            return
        end if
        select case(tree%nodes(j)%kind)
        case(name_node)
            associate(b=>bindings(j))
                if (b%declared_shape%first/=0) call literal_extents(v,b%declared_shape,values, &
                    upper_vector=b%upper_vector,lower_vector=b%lower_vector)
            end associate
        case(array_node)
            if (size(values)==1) values(1)=constructor_size(tree,facts,j)
        end select
    end subroutine

    integer function array_elements(v,tree,facts,node,bindings) result(total)
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        type(type_fact), intent(in) :: facts(:)
        integer, intent(in) :: node
        type(reference_binding), optional, intent(in) :: bindings(:)
        integer :: j
        total=-1
        j=operand(tree,node)
        if (facts(j)%rank==1.and.facts(j)%extent(1)>=0) then
            total=facts(j)%extent(1)
            return
        end if
        select case(tree%nodes(j)%kind)
        case(array_node)
            total=constructor_size(tree,facts,j)
        case(name_node)
            if (present(bindings)) total=element_count(v,bindings(j)%declared_shape,facts(j)%rank, &
                upper_vector=bindings(j)%upper_vector,lower_vector=bindings(j)%lower_vector)
        end select
    end function

    integer function constructor_size(tree,facts,j) result(total)
        type(expression_tree), intent(in) :: tree
        type(type_fact), intent(in) :: facts(:)
        integer, intent(in) :: j
        integer :: item,n,limits(3),k,i,trips
        total=0
        item=tree%nodes(j)%child
        do while(item/=0)
            if (tree%nodes(item)%kind==control_node) then
                ! Count the sequence independently of the values contributed
                ! by each iteration. Nested implied DOs were visited first.
                n=total
                total=-1
                limits=1
                k=tree%nodes(item)%child
                if (k==0) return
                if (tree%nodes(k)%kind==type_spec_node) k=tree%nodes(k)%next
                do i=1,3
                    if (k==0) exit
                    limits(i)=facts(k)%integer_value
                    k=tree%nodes(k)%next
                end do
                if (any(limits==unknown_bound).or.limits(3)==0) return
                trips=0
                if ((limits(3)>0.and.limits(2)>=limits(1)).or.(limits(3)<0.and.limits(2)<=limits(1))) &
                    trips=1+(limits(2)-limits(1))/limits(3)
                if (trips>huge(n)/max(1,n)) return
                total=n*trips
                return
            else if (tree%nodes(item)%kind/=type_spec_node) then
                n=1
                if (tree%nodes(item)%kind==implied_do_node) then
                    n=facts(item)%extent(1)
                else if (facts(item)%rank/=0) then
                    n=sequence_size(facts(item)%rank,facts(item)%extent,facts(item)%lower)
                end if
                if (n<0.or.n>huge(total)-total) then
                    total=-1
                    return
                end if
                total=total+n
            end if
            item=tree%nodes(item)%next
        end do
    end function

    ! Different symbolic selectors can denote the same kind. Only
    ! distinct decimal values prove a conflict without a target model.
    subroutine matching_kind(self,x,y,reason,missing)
        class(argument_check), intent(inout) :: self
        type(type_fact), intent(in) :: x,y
        integer, intent(in) :: reason
        integer, optional, intent(in) :: missing
        if (x%kind_value>0.and.y%kind_value>0) then
            if (x%kind_value/=y%kind_value) call self%reject(reason)
            return
        end if
        if (x%kind_form/=kind_unknown.and.same_kind(x,y)) return
        if (x%kind_form==kind_explicit.and.y%kind_form==kind_explicit.and. &
            verify(trim(x%kind),'0123456789')==0.and.verify(trim(y%kind),'0123456789')==0) then
            if (significant(x%kind)/=significant(y%kind)) call self%reject(reason)
        else if (present(missing)) then
            call self%uncertain(missing)
        else
            call self%uncertain(reason)
        end if
    contains
        pure function significant(digits) result(value)
            character(*), intent(in) :: digits
            character(len(digits)) :: value
            integer :: first
            first=verify(digits,'0')
            value=''
            if (first>0) value=digits(first:)
        end function
    end subroutine

    logical function signed_literal(v,tree,j,form,sign) result(known)
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        integer, intent(in) :: j
        integer, intent(out) :: sign
        type(lexical_form), intent(out) :: form
        integer :: i
        known=.false.
        sign=1
        i=j
        do
            select case(tree%nodes(i)%kind)
            case (negative)
                sign=-sign
            case (positive,group_node)
            case (literal_node)
                exit
            case default
                return
            end select
            i=tree%nodes(i)%child
        end do
        call describe_atom(v%text,v%lo,v%hi,tree%nodes(i)%first,tree%nodes(i)%last,form)
        known=form%constraint==0
    end function

    ! Inspect decimal digits without converting to host real. Units
    ! saturate at two: only comparisons against zero and one are needed.
    function number_evidence(v,tree,a) result(n)
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        integer, intent(in) :: a
        type(literal_number) :: n
        type(lexical_form) :: form
        integer :: sign,t,offset
        logical :: point
        if (.not.signed_literal(v,tree,a,form,sign)) return
        if (form%rule/=real_rule.and.form%rule/=integer_rule) return
        point=.false.
        offset=v%lo(form%body%token)
        do t=offset+form%body%first,offset+form%body%last
            if (v%text(t)=='.') then
                point=.true.
            else if (point) then
                if (v%text(t)/='0') n%fraction=.true.
            else
                n%units=min(2,10*n%units+iachar(v%text(t))-iachar('0'))
            end if
        end do
        n%zero=n%units==0.and..not.n%fraction
        n%negative=sign<0.and..not.n%zero
        n%exponent=form%exponent%token/=0
        n%known=.true.
    end function

    ! Only the relation to a possible rank matters. Saturating at 16
    ! avoids host integer overflow even for very long literal spellings.
    logical function literal_axis(v,tree,j,axis) result(known)
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        integer, intent(in) :: j
        integer, intent(out) :: axis
        type(lexical_form) :: form
        integer :: t,sign,offset
        known=.false.
        if (.not.signed_literal(v,tree,j,form,sign)) return
        if (form%rule/=integer_rule) return
        offset=v%lo(form%body%token)
        axis=0
        do t=offset+form%body%first,offset+form%body%last
            axis=min(16,10*axis+iachar(v%text(t))-iachar('0'))
        end do
        axis=sign*axis
        known=.true.
    end function
end module
