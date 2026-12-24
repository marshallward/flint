! Argument eligibility after association and operand inference. An unknown
! condition must never hide a contradiction in a different argument.
module intrinsic_checks
    use iso_fortran_env, only: int8
    use intrinsic_arguments, only: argument_map, matched
    use type_facts, only: type_fact, reference_binding, arguments_valid, arguments_invalid, arguments_unknown
    use expressions, only: expression_tree, name_node, literal_node, group_node, component_node, positive, negative
    use flint_lexical, only: lexical_form, describe_atom, integer_rule
    use semantic_views, only: semantic_source
    use symbols, only: local_names, entity_ref, declared_shape, whole, unknown
    use declarations, only: span
    use syntax, only: statement
    use array_specs, only: array_spec, read_array_spec
    implicit none
    private
    public :: check_size, argument_reason_label
    integer, parameter :: association=1, array_required=2, array_unknown=3, availability=4, &
        assumed_size_dim=5, dim_integer=6, dim_range=7, dim_unknown=8, kind_integer=9, &
        kind_constant=10, kind_unknown=11
    character(24), parameter :: argument_reason_label(0:11)=[character(24) :: '', 'association', &
        'array_required','array_unknown','array_availability','assumed_size_dim','dim_integer_scalar', &
        'dim_range','dim_unknown','kind_integer_scalar','kind_constant','kind_unknown']
contains
    ! J3/24-007 16.9.194. Check the argument requirements independently
    ! of the result kind and the processor's supported integer kinds.
    subroutine check_size(args,v,tree,st,scope,names,facts,bindings,status,reason)
        type(argument_map), intent(in) :: args
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        type(statement), intent(in) :: st(0:)
        integer, intent(in) :: scope
        type(local_names), intent(in) :: names
        type(type_fact), intent(in) :: facts(:)
        type(reference_binding), intent(in) :: bindings(:)
        integer(int8), intent(out) :: status,reason
        type(entity_ref) :: ref
        type(array_spec) :: spec
        type(span) :: shape
        integer :: a,d,k,rank,axis
        logical :: assumed_size,assumed_rank

        status=arguments_valid
        reason=0
        if (args%status/=matched) then
            call reject(association)
            return
        end if
        a=operand(args%value(1))
        d=args%value(2)
        k=args%value(3)
        rank=facts(a)%rank
        assumed_size=.false.
        assumed_rank=.false.
        ref=local_object(a)
        if (ref%entity>0) then
            if (ref%pointer.or.ref%allocatable.or.ref%optional) call uncertain(availability)
            shape=declared_shape(st,ref)
            if (shape%first/=0.and..not.ref%constant) then
                if (rank<0.or.v%text(v%hi(shape%last-1))=='*') then
                    call read_array_spec(v,shape,spec)
                    assumed_size=spec%rule==824.or.spec%rule==825
                    assumed_rank=spec%rule==827
                end if
            end if
        else if (tree%nodes(a)%kind==name_node.or.tree%nodes(a)%kind==component_node) then
            ! Rank alone cannot establish availability of a component or import.
            call uncertain(array_unknown)
        end if
        if (rank==0) call reject(array_required)
        if (rank<0.and..not.assumed_rank) call uncertain(array_unknown)
        if (assumed_size.and.d==0) call reject(assumed_size_dim)
        if (d/=0) then
            call integer_scalar(d,dim_integer,dim_unknown)
            if (literal_axis(v,tree,d,axis)) then
                if (axis<1.or.(rank>=0.and.axis>rank)) call reject(dim_range)
                if (assumed_size.and.axis==rank) call reject(assumed_size_dim)
                if (rank<0) call uncertain(dim_unknown)
            else
                call uncertain(dim_unknown)
            end if
        end if
        if (k==0) return
        call integer_scalar(k,kind_integer,kind_unknown)
        k=operand(k)
        select case(tree%nodes(k)%kind)
        case (literal_node)
            ! No target-dependent evaluation of a written KIND value.
        case (name_node)
            ref=local_object(k)
            if (ref%entity>0) then
                if (.not.ref%constant) call reject(kind_constant)
            else if (bindings(k)%object_slot==0.or.bindings(k)%object_owner/=0) then
                call uncertain(kind_unknown)
            end if
        case default
            call uncertain(kind_unknown)
        end select
    contains
        subroutine uncertain(code)
            integer, intent(in) :: code
            if (status/=arguments_valid) return
            status=arguments_unknown
            reason=int(code,int8)
        end subroutine

        subroutine reject(code)
            integer, intent(in) :: code
            if (status==arguments_invalid) return
            status=arguments_invalid
            reason=int(code,int8)
        end subroutine

        subroutine integer_scalar(j,conflict,missing)
            integer, intent(in) :: j,conflict,missing
            associate(f=>facts(j))
                if (f%rank>0.or.(f%category/=unknown.and.f%category/=whole)) call reject(conflict)
                if (f%rank<0.or.f%category==unknown) call uncertain(missing)
            end associate
        end subroutine

        integer function operand(j) result(i)
            integer, intent(in) :: j
            i=j
            do while (tree%nodes(i)%kind==group_node)
                i=tree%nodes(i)%child
            end do
        end function

        function local_object(j) result(obj)
            integer, intent(in) :: j
            type(entity_ref) :: obj
            integer :: t
            if (tree%nodes(j)%kind/=name_node) return
            if (facts(j)%associate_token/=0.or.facts(j)%index_token/=0) return
            if (bindings(j)%object_slot/=0.and.bindings(j)%declaration_token==0) return
            t=tree%nodes(j)%token
            obj=names%find(v%text,v%lo,v%hi,v%hash,t,scope,.true.)
        end function

    end subroutine

    ! Only the relation to a possible rank matters. Saturating at 16
    ! avoids host integer overflow even for very long literal spellings.
    logical function literal_axis(v,tree,j,axis) result(known)
        type(semantic_source), intent(in) :: v
        type(expression_tree), intent(in) :: tree
        integer, intent(in) :: j
        integer, intent(out) :: axis
        type(lexical_form) :: form
        integer :: i,t,sign,offset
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
        if (form%rule/=integer_rule.or.form%constraint/=0) return
        offset=v%lo(form%body%token)
        axis=0
        do t=offset+form%body%first,offset+form%body%last
            axis=min(16,10*axis+iachar(v%text(t))-iachar('0'))
        end do
        axis=sign*axis
        known=.true.
    end function
end module
