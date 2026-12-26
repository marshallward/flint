! A summary owns its spellings. No token from the provider is interpreted
! in the caller's view. Only typed indexes need this information.
module procedure_interfaces
    use array_values, only: array_info,resolved_facts
    use array_values, only: bound_term,integer_terms,integer_operation,unknown_bound
    use expressions, only: expression_tree,read_expression,parse_complete,name_node,literal_node,negative,reference_node
    use action_syntax, only: assignment_spec,read_assignment
    use declared_types, only: whole,same_name,read_specification,type_specification,facts_for
    use flint_statements, only: stmt_assignment,stmt_function,stmt_implicit,stmt_declaration
    use array_specs, only: sequence_size
    use kind_queries, only: kind_query, read_query
    use iso_fortran_env, only: int16
    use semantic_views, only: semantic_source
    use syntax, only: statement
    use procedure_headers, only: header_spec, read_procedure_header
    use declarations, only: attr_intent, attr_contiguous, attr_value, span
    use declared_types, only: declaration_lookup, entity_ref, declaration_facts
    use declared_types, only: is_optional, is_pointer, is_allocatable, &
                              is_assumed_shape, is_assumed_size, record_shape
    use declared_types, only: read_intent, intent_unspecified, intent_in, intent_out, intent_inout
    use type_facts, only: type_fact, selector, kind_default, kind_double
    use attribute_objects, only: object_list, attribute_object, read_objects
    use array_specs, only: array_spec_rank, element_count
    use flint_statements, only: stmt_contains, stmt_optional, stmt_dimension, stmt_pointer, stmt_allocatable, stmt_intent, &
                               stmt_value, stmt_contiguous
    implicit none
    private
    public :: procedure_interface, dummy_characteristics, read_interface
    public :: intent_unspecified, intent_in, intent_out, intent_inout
    type dummy_characteristics
        type(type_fact) :: declared
        type(kind_query), allocatable :: query
        integer(int16) :: attributes=0
        integer :: intent=intent_unspecified
        integer :: elements=-1, extent_dummy=0
        logical :: assumed_shape=.false., contiguous=.false., value=.false., parameterized=.false.
    end type
    type procedure_interface
        integer :: opening=0
        logical :: elemental=.false.
        character(63), allocatable :: names(:)
        type(dummy_characteristics), allocatable :: dummy(:)
        type(bound_term), allocatable :: formula(:)
    contains
        procedure :: integer_result
    end type
contains
    integer function integer_result(self,values) result(x)
        class(procedure_interface), intent(in) :: self
        integer, intent(in) :: values(:)
        integer :: stack(128),i,n
        x=unknown_bound
        if (.not.allocated(self%formula)) return
        if (size(values)/=size(self%dummy).or.any(values==unknown_bound)) return
        n=0
        do i=1,size(self%formula)
            associate(term=>self%formula(i))
                select case(term%op)
                case(name_node)
                    n=n+1
                    stack(n)=values(term%value)
                case(literal_node)
                    n=n+1
                    stack(n)=term%value
                case(negative)
                    stack(n)=-stack(n)
                case default
                    n=n-1
                    stack(n)=integer_operation(term%op,stack(n),stack(n+1))
                end select
                if (stack(n)==unknown_bound) return
            end associate
        end do
        if (n==1) x=stack(1)
    end function

    subroutine read_interface(v,st,s,sig,names)
        class(declaration_lookup), intent(in) :: names
        type(entity_ref) :: ref
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: st(0:)
        integer, intent(in) :: s
        type(procedure_interface), intent(out) :: sig
        type(header_spec) :: h
        type(declaration_facts) :: info
        type(array_info) :: bounds
        type(object_list) :: objects
        type(attribute_object) :: obj
        integer :: n,i,j,k,t,d,a,last
        sig%opening=s
        call read_procedure_header(v,st(s),s,h)
        if (.not.h%complete.or.st(s)%closing<=s) return
        sig%elemental=h%elemental
        n=max(0,(h%arguments%last-h%arguments%first)/2)
        allocate(sig%names(n))
        do i=1,n
            t=h%arguments%first+2*i-1
            if (v%hash(t)==0) return ! alternate return
            sig%names(i)=selector(v,v%lo(t),v%hi(t))
        end do
        allocate(sig%dummy(n))
        if (n==0) then
            call result_formula()
            return
        end if
        do i=s+1,min(st(s)%closing-1,size(v%stmt)-1)
            if (st(i)%scope/=s) cycle
            if (st(i)%kind==stmt_contains) exit
            a=st(i)%code
            last=v%stmt(i+1)
            if (allocated(st(i)%decl)) then
                associate(decl=>st(i)%decl)
                    do j=1,size(decl%entities)
                        d=slot(decl%entities(j)%tokens%first)
                        if (d==0) cycle
                        ref=names%find(v%text,v%lo,v%hi,v%hash,decl%entities(j)%tokens%first,s,.false.)
                        if (ref%statement/=i.or.ref%entity/=j) cycle
                        call resolved_facts(v,st,names,ref,info,bounds)
                        associate(arg=>sig%dummy(d),f=>sig%dummy(d)%declared)
                            arg%attributes=ior(arg%attributes,info%attributes)
                            f%category=info%spec%category
                            f%storage_bytes=info%spec%storage_bytes
                            f%char_length=info%spec%char_length
                            if (info%spec%type_name/=0) then
                                f%type_name=info%spec%type_name
                                arg%parameterized=decl%spec%last>f%type_name+1
                            end if
                            if (f%rank<0) f%rank=info%rank
                            if (info%shape%first/=0.or.info%rank>0) then
                                f%rank=bounds%rank
                                f%lower=bounds%lower
                                f%extent=bounds%extent
                                if (info%shape%first/=0) call count_elements(d,info%shape)
                            end if
                            if (info%spec%default_kind) call f%set_kind(kind_default)
                            if (info%spec%double_precision) call f%set_kind(kind_double)
                            t=info%spec%selector%first
                            if (t/=0.and.t==info%spec%selector%last) then
                                call f%set_selector(selector(v,v%lo(t),v%hi(t)),0)
                            else if (t/=0) then
                                arg%query=read_query(v,info%spec%selector)
                            end if
                            arg%contiguous=arg%contiguous.or.decl%has(attr_contiguous)
                            arg%value=arg%value.or.decl%has(attr_value)
                            do k=1,size(decl%attributes)
                                if (decl%attributes(k)%kind==attr_intent) call intent_spec(d,decl%attributes(k)%first+2)
                            end do
                        end associate
                    end do
                end associate
            else
                select case(st(i)%kind)
                case(stmt_optional,stmt_intent,stmt_contiguous,stmt_value)
                    do t=merge(a+4,a+1,st(i)%kind==stmt_intent),last
                        if (v%hash(t)==0) cycle
                        d=slot(t)
                        if (d==0) cycle
                        select case(st(i)%kind)
                        case(stmt_optional)
                            sig%dummy(d)%attributes=ior(sig%dummy(d)%attributes,is_optional)
                        case(stmt_contiguous)
                            sig%dummy(d)%contiguous=.true.
                        case(stmt_value)
                            sig%dummy(d)%value=.true.
                        case(stmt_intent)
                            call intent_spec(d,a+2)
                        end select
                    end do
                case(stmt_dimension,stmt_pointer,stmt_allocatable)
                    objects=read_objects(v,st(i),i)
                    do while(objects%next(v,obj))
                        d=slot(obj%name)
                        if (d==0) cycle
                        ! Explicitly typed dummies already have the merged
                        ! attributes and shape, in either statement order.
                        ref=names%find(v%text,v%lo,v%hi,v%hash,obj%name,s,.false.)
                        if (ref%entity>0) cycle
                        associate(flags=>sig%dummy(d)%attributes)
                            if (st(i)%kind==stmt_pointer) flags=ior(flags,is_pointer)
                            if (st(i)%kind==stmt_allocatable) flags=ior(flags,is_allocatable)
                        end associate
                        if (obj%shape%first/=0) call shape(d,obj%shape)
                    end do
                end select
            end if
        end do
        do d=1,n
            associate(arg=>sig%dummy(d))
                arg%assumed_shape=iand(arg%attributes,is_assumed_shape)/=0.and. &
                                  iand(arg%attributes,ior(is_pointer,is_allocatable))==0
            end associate
        end do
        call result_formula()
    contains
        ! Retain only a straight-line pure function with a single result
        ! assignment over required scalar integer dummies and literals.
        ! No calls, host reads, control flow or provider tokens survive.
        subroutine result_formula()
            type(expression_tree) :: tree
            type(assignment_spec) :: assignment
            type(type_specification) :: spec
            type(bound_term), allocatable :: terms(:)
            integer :: result_token,body,p,q
            if (st(s)%kind/=stmt_function.or.h%impure_prefix.or..not.(h%pure_prefix.or.h%elemental)) return
            if (st(s)%closing>size(v%stmt)-1.or.n>16) return
            do p=1,n
                associate(arg=>sig%dummy(p))
                    if (arg%declared%category/=whole.or.arg%declared%rank/=0) return
                    if (arg%declared%kind_form/=kind_default.or.iand(arg%attributes,is_optional)/=0) return
                    if (arg%intent/=intent_in.and..not.arg%value) return
                    if (iand(arg%attributes,ior(is_pointer,is_allocatable))/=0) return
                end associate
            end do
            result_token=h%name
            if (h%result_name/=0) result_token=h%result_name
            if (h%result_type%first/=0) then
                spec=read_specification(v,h%result_type%first,h%result_type%last)
            else
                ref=names%find(v%text,v%lo,v%hi,v%hash,result_token,s,.false.)
                if (ref%entity<=0) return
                info=facts_for(v,st,ref,names)
                if (info%rank/=0.or.iand(info%attributes,ior(is_pointer,is_allocatable))/=0) return
                spec=info%spec
            end if
            if (spec%category/=whole.or..not.spec%default_kind) return
            body=st(s)%closing-1
            if (body<=s.or.st(body)%kind/=stmt_assignment) return
            do p=s+1,body-1
                if (st(p)%kind/=stmt_declaration.and.st(p)%kind/=stmt_implicit) return
            end do
            assignment=read_assignment(v,st(body)%code,v%stmt(body+1))
            if (assignment%lhs%first==0.or.assignment%lhs%first/=assignment%lhs%last.or.assignment%pointer) return
            if (.not.same_name(v%text,v%lo,v%hi,v%hash,result_token,assignment%lhs%first)) return
            call read_expression(v,assignment%rhs,tree)
            if (tree%status/=parse_complete.or.tree%root==0) return
            call integer_terms(v,tree,tree%root,terms)
            if (.not.allocated(terms)) return
            do p=1,size(terms)
                if (terms(p)%op==reference_node) return
                if (terms(p)%op/=name_node) cycle
                q=findloc(sig%names,terms(p)%name,dim=1)
                if (q==0) return
                terms(p)%value=q
            end do
            call move_alloc(terms,sig%formula)
        end subroutine

        integer function slot(token)
            integer, intent(in) :: token
            slot=findloc(sig%names,selector(v,v%lo(token),v%hi(token)),dim=1)
        end function
        subroutine shape(index,bounds)
            integer, intent(in) :: index
            type(span), intent(in) :: bounds
            integer :: rule
            sig%dummy(index)%declared%rank=array_spec_rank(v,bounds,rule)
            call record_shape(rule,sig%dummy(index)%attributes)
            call count_elements(index,bounds)
        end subroutine
        subroutine count_elements(index,bounds)
            integer, intent(in) :: index
            type(span), intent(in) :: bounds
            associate(arg=>sig%dummy(index))
                if (iand(arg%attributes,ior(is_assumed_size,is_assumed_shape))/=0) return
                ! A simple dimension (n) can depend on another dummy.
                ! Store its position, never the provider's bound token.
                if (arg%declared%rank==1.and.bounds%last==bounds%first+2) then
                    if (v%hash(bounds%first+1)/=0) then
                        arg%extent_dummy=slot(bounds%first+1)
                        if (arg%extent_dummy/=0) return
                    end if
                end if
                arg%elements=sequence_size(arg%declared%rank,arg%declared%extent,arg%declared%lower)
                if (arg%elements<0) arg%elements=element_count(v,bounds,arg%declared%rank)
            end associate
        end subroutine
        subroutine intent_spec(index,token)
            integer, intent(in) :: index,token
            sig%dummy(index)%intent=read_intent(v,token,last)
        end subroutine
    end subroutine
end module
