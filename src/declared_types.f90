! Local declaration identities and type, rank and role inquiries.
module declared_types
    use iso_fortran_env, only: int16
    use array_specs, only: array_spec_rank, literal_bound, literal_extents, dimension_spec, ordinary_bound, bounds_rank
    use array_specs, only: constructor_extent
    use declarations, only: attr_rank, attr_protected
    use type_selectors, only: type_selector, read_selector
    use procedure_headers, only: header_spec, read_procedure_header, dummy_arguments
    use declarations, only: span, spelling, attr_optional, attr_allocatable, attr_target, attr_intent, attr_external
    use bulk_scanner, only: folded_code
    use syntax, only: statement
    use semantic_views, only: semantic_source
    use flint_statements, only: stmt_type, stmt_function, stmt_subroutine
    implicit none
    private
    public :: entity_role, object_role, parameter_role, component_role, dummy_role, procedure_role
    public :: argument_lists, function_header
    public :: entity_ref, declared_entity, same_name
    public :: declaration_facts, facts_for, declared_shape, declared_rank, type_specification, read_specification
    public :: declared_length
    integer, parameter, public :: unknown=0, whole=1, floating=2, cmplx_type=3, boolean=4, string_type=5, derived=6
    character(10), parameter, public :: type_label(0:6)=[character(10):: &
        'unknown','integer','real','complex','logical','character','derived']
    public :: numeric_type, integer_type, real_type, prefix_result
    integer, parameter :: integer_type=-1,real_type=-2
    integer, parameter :: object_role=1, parameter_role=2, component_role=3, dummy_role=4, procedure_role=5

    ! Positive evidence. Only a complete local declaration
    ! permits a caller to interpret an unset attribute as false.
    integer(int16), parameter, public :: attributes_known=1, is_constant=2, is_pointer=4, is_allocatable=8, &
        is_optional=16, is_assumed_size=32, is_assumed_rank=64, is_target=128, is_dummy=256, &
        is_procedure=512, is_assumed_type=1024, is_unlimited=2048, is_input=4096, is_assumed_shape=8192, &
        is_polymorphic=16384, is_protected=ibset(0_int16,15)
    public :: mark_optional_dummy, record_shape
    integer, parameter, public :: intent_unspecified=0, intent_in=1, intent_out=2, intent_inout=3
    public :: read_intent
    ! References belong to one token stream. A zero statement is a miss;
    ! entity is the one-based declarator, or zero for a type definition.
    type entity_ref
        integer :: scope=0, statement=0, entity=0, name=0
        logical :: callable=.false.
        type(span) :: separate_shape
        integer(int16) :: attributes=0
        ! RHS of the named constant definition, excluding the equals sign.
        type(span) :: constant_value
        type(span) :: separate_coshape
        logical :: unstable=.false.
    end type
    ! A declaration can refer to other entities in its declaring scope.
    ! Keep lookup independent of the procedure and project summaries.
    type, abstract, public :: declaration_lookup
    contains
        procedure(find_entity), deferred :: find
        procedure(visible_function), deferred :: allows_intrinsic
        procedure(local_value), deferred :: specification_value
    end type
    abstract interface
        integer function local_value(self,v,items,scope,t,values)
            import declaration_lookup,semantic_source,statement
            class(declaration_lookup), target, intent(in) :: self
            type(semantic_source), intent(in) :: v
            type(statement), intent(in) :: items(0:)
            integer, intent(in) :: scope,t,values(:)
        end function
        logical function visible_function(self,v,items,t,scope,linked)
            import declaration_lookup,semantic_source,statement
            class(declaration_lookup), intent(in) :: self
            type(semantic_source), intent(in) :: v
            type(statement), intent(in) :: items(0:)
            integer, intent(in) :: t,scope
            logical, intent(in) :: linked
        end function
        function find_entity(self,text,lo,hi,hash,t,owner,host,derived,procedures) result(ref)
            import declaration_lookup, entity_ref
            class(declaration_lookup), intent(in) :: self
            character, intent(in) :: text(:)
            integer, intent(in) :: lo(:),hi(:),hash(:),t,owner
            logical, intent(in) :: host
            logical, optional, intent(in) :: derived,procedures
            type(entity_ref) :: ref
        end function
    end interface
    integer, parameter :: prefix_result=-2
    ! Borrow token spans from the same view as the entity_ref. The selector
    ! may be an expression; its meaning belongs to the declaring scope.
    type type_specification
        integer :: category=unknown, type_name=0
        type(span) :: selector
        logical :: default_kind=.false., double_precision=.false.
        integer(int16) :: storage_bytes=0
        integer :: char_length=-1
        integer(int16) :: attributes=0
    end type
    type declaration_facts
        type(type_specification) :: spec
        type(span) :: shape
        type(span) :: upper_vector,lower_vector
        integer :: rank=-1
        integer(int16) :: attributes=0
    end type
contains
    ! R828 permits both INOUT and the two-token spelling IN OUT.
    integer function read_intent(v,t,last) result(mode)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: t,last
        mode=intent_unspecified
        if (t>=last) return
        select case(spelling(v%text,v%lo,v%hi,t))
        case('in')
            select case(spelling(v%text,v%lo,v%hi,t+1))
            case(')')
                mode=intent_in
            case('out')
                mode=intent_inout
            end select
        case('out')
            mode=intent_out
        case('inout')
            mode=intent_inout
        end select
    end function

    pure integer function intrinsic_category(spec) result(category)
        character(*), intent(in) :: spec
        select case(spec)
        case ('integer')
            category=whole
        case ('real','double','doubleprecision')
            category=floating
        case ('complex','doublecomplex')
            category=cmplx_type
        case ('logical')
            category=boolean
        case ('character')
            category=string_type
        case default
            category=unknown
        end select
    end function

    pure integer function numeric_type(spec) result(ty)
        character(*), intent(in) :: spec
        select case(intrinsic_category(spec))
        case (whole)
            ty=integer_type
        case (floating)
            ty=real_type
        case default
            ty=0
        end select
    end function

    function read_specification(v,a,b) result(spec)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: a,b
        type(type_specification) :: spec
        character(16) :: word
        type(type_selector) :: params
        integer :: first,last,width
        first=a
        last=b
        word=spelling(v%text,v%lo,v%hi,a)
        if (word=='type'.or.word=='class') then
            if (b<a+3) return
            if (b==a+3.and.spelling(v%text,v%lo,v%hi,a+2)=='*') then
                spec%attributes=merge(is_assumed_type,is_unlimited,word=='type')
                return
            end if
            if (v%hash(a+2)==0) return
            ! R703 also permits TYPE(intrinsic-type-spec). Interpret
            ! selectors inside that wrapper in their original token view.
            if (word=='type') then
                word=spelling(v%text,v%lo,v%hi,a+2)
                first=a+2
                last=b-1
                if (word=='double'.and.first==last) word=''
            end if
            if (intrinsic_category(word)==unknown) then
                spec%category=derived
                spec%type_name=a+2
                if (word=='class') spec%attributes=is_polymorphic
                return
            end if
        end if
        spec%category=intrinsic_category(word)
        if (spec%category==unknown) return
        if (word=='double'.or.word=='doubleprecision'.or.word=='doublecomplex') then
            spec%double_precision=.true.
        else if (first==last) then
            spec%default_kind=.true.
            if (spec%category==string_type) spec%char_length=1
        else if (spelling(v%text,v%lo,v%hi,first+1)=='(') then
            params = read_selector(v, first, last)
            if (.not. params%complete) return
            spec%selector = params%kind
            if (spec%category==string_type) spec%char_length=declared_length(v,params%length,1)
            spec%default_kind = params%kind%first == 0
        else if (spec%category == string_type) then
            ! CHARACTER*len supplies only a length.
            spec%default_kind = .true.
            spec%char_length=declared_length(v,span(first+2,last),-1)
        else if (last==first+2.and.spelling(v%text,v%lo,v%hi,first+1)=='*') then
            if (literal_bound(v,span(last,last),width)) then
                if (width>0.and.width<=32) spec%storage_bytes=int(width,int16)
            end if
        end if
    end function

    integer function declared_length(v,tokens,fallback) result(n)
        type(semantic_source), intent(in) :: v
        type(span), intent(in) :: tokens
        integer, intent(in) :: fallback
        integer :: value
        n=fallback
        if (tokens%first==0) return
        n=-1
        if (literal_bound(v,tokens,value)) n=max(0,value)
    end function

    ! An omitted RESULT clause makes the function name the result name.
    subroutine function_header(v,item,s,result_name,spec,elemental)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: item
        integer, intent(in) :: s
        integer, intent(out) :: result_name
        type(type_specification), intent(out) :: spec
        logical, intent(out) :: elemental
        type(header_spec) :: h

        call read_procedure_header(v, item, s, h)
        result_name = h%name
        if (h%result_name /= 0) result_name = h%result_name
        elemental = h%elemental
        if (h%result_type%first /= 0) spec = read_specification(v, h%result_type%first, h%result_type%last)
    end subroutine

    ! Binding only needs the presence of array syntax, even for assumed
    ! rank. Avoid reading the type or counting dimensions on that path.
    function declared_shape(items, ref, rank_unknown) result(shape)
        type(statement), intent(in) :: items(0:)
        type(entity_ref), intent(in) :: ref
        logical, optional, intent(out) :: rank_unknown
        type(span) :: shape
        if (present(rank_unknown)) rank_unknown=.false.
        if (ref%entity > 0) shape = items(ref%statement)%decl%shape(ref%entity, rank_unknown)
        if (shape%first == 0) shape = ref%separate_shape
    end function

    function facts_for(v,items,ref,names,axes) result(f)
        type(dimension_spec), optional, intent(out) :: axes(:)
        class(declaration_lookup), optional, intent(in) :: names
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        type(entity_ref), intent(in) :: ref
        type(declaration_facts) :: f
        integer :: t
        logical :: elemental
        if (ref%entity == prefix_result) then
            call function_header(v, items(ref%scope), ref%scope, t, f%spec, elemental)
        else if (ref%entity > 0) then
            associate (s => items(ref%statement)%decl%spec)
                f%spec = read_specification(v, s%first, s%last)
                if (f%spec%category==string_type) f%spec%char_length=declared_length(v, &
                    items(ref%statement)%decl%entities(ref%entity)%length_spec(),f%spec%char_length)
            end associate
        end if
        f%rank=declared_rank(v,items,ref,f%shape,f%attributes,names,f%upper_vector,f%lower_vector,axes)
        f%attributes=ior(f%attributes,f%spec%attributes)
    end function

    integer function declared_rank(v,items,ref,bounds,attributes,names,upper_vector,lower_vector,axes) result(rank)
        type(dimension_spec), optional, intent(out) :: axes(:)
        type(span), optional, intent(out) :: upper_vector,lower_vector
        class(declaration_lookup), optional, intent(in) :: names
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        type(entity_ref), intent(in) :: ref
        type(span), optional, intent(out) :: bounds
        integer(int16), optional, intent(out) :: attributes
        integer :: rule,i,value,sizes(2)
        type(dimension_spec) :: candidate
        type(span) :: shape,lo,hi,expr
        logical :: rank_unknown
        rank=-1
        if (present(attributes)) attributes=ref%attributes
        if (present(attributes).and.ref%entity>0) then
            associate(attrs=>items(ref%statement)%decl%attributes)
                do i=1,size(attrs)
                    if (attrs(i)%kind/=attr_intent.or.attrs(i)%last<attrs(i)%first+3) cycle
                    if (read_intent(v,attrs(i)%first+2,attrs(i)%last)==intent_in) attributes=ior(attributes,is_input)
                end do
            end associate
        end if
        if (ref%callable) then
            ! An implicit-interface external with a declared intrinsic
            ! result type must have a scalar result (15.4.2.2).
            if (ref%entity>0) then
                associate(decl=>items(ref%statement)%decl)
                    if (.not.decl%is_procedure.or.decl%has(attr_external)) rank=0
                end associate
            end if
            return
        end if
        if (ref%entity <= 0 .and. ref%entity /= prefix_result .and. ref%separate_shape%first == 0) return
        shape = declared_shape(items, ref, rank_unknown)
        if (present(bounds)) bounds=shape
        if (rank_unknown) then
            associate(attrs=>items(ref%statement)%decl%attributes)
                do i=1,size(attrs)
                    if (attrs(i)%kind/=attr_rank.or.attrs(i)%last<attrs(i)%first+3) cycle
                    expr=span(attrs(i)%first+2,attrs(i)%last-1)
                    hi=expr
                    if (present(names)) then
                        if (named_size(expr,hi)/=ordinary_bound) return
                    end if
                    if (.not.literal_bound(v,hi,value)) return
                    if (value<0.or.value>15) return
                    rank=value
                    if (rank>0.and.present(attributes)) call record_shape(820,attributes)
                    return
                end do
            end associate
            return
        end if
        if (shape%first == 0) then
            rank = 0
        else
            rank = array_spec_rank(v, shape, rule,candidate,axes)
            if (present(names).and.candidate%rule/=0) then
                sizes(1)=named_size(candidate%lower,lo)
                sizes(2)=named_size(candidate%upper,hi)
                if (any(sizes/=ordinary_bound)) rank=bounds_rank(v,candidate,sizes)
                if (candidate%upper%first>0.and.rank>0) then
                    if (lo%first/=candidate%lower%first.or.hi%first/=candidate%upper%first.or. &
                        constructor(lo).or.constructor(hi)) then
                        if (present(upper_vector)) upper_vector=hi
                        if (present(lower_vector)) lower_vector=lo
                    end if
                end if
            end if
            if (present(attributes).and.rank/=0) call record_shape(rule,attributes)
        end if
    contains
        logical function constructor(tokens)
            type(span), intent(in) :: tokens
            constructor=.false.
            if (tokens%first==0.or.tokens%last<=tokens%first+1) return
            select case(spelling(v%text,v%lo,v%hi,tokens%first))
            case('[','(/')
                constructor=.true.
            end select
        end function

        ! R818/R821: the vector's extent determines rank. Its values
        ! are not needed. Never recurse into another symbolic bound.
        integer function named_size(bound,initializer) result(n)
            type(span), intent(out) :: initializer
            type(span), intent(in) :: bound
            type(entity_ref) :: source,limit
            type(span) :: dims
            integer :: t,extent(1),form,k
            logical :: unresolved
            n=ordinary_bound
            initializer=bound
            t=bound%first
            if (t==0.or.t/=bound%last) return
            if (v%hash(t)==0) return
            source=names%find(v%text,v%lo,v%hi,v%hash,t,ref%scope,.true.)
            if (source%statement==0) return
            dims=declared_shape(items,source,unresolved)
            if (unresolved) n=-1
            if (source%constant_value%first/=0) initializer=source%constant_value
            if (dims%first==0) return
            call literal_extents(v,dims,extent)
            n=extent(1)
            ! One more lookup for n(k). Resolve k in n's declaring
            ! scope, even if the consumer has a local k of its own.
            if (n<0.and.dims%last==dims%first+2) then
                t=dims%first+1
                if (v%hash(t)/=0) then
                    limit=names%find(v%text,v%lo,v%hi,v%hash,t,source%scope,.true.)
                    if (limit%constant_value%first/=0) then
                        if (literal_bound(v,limit%constant_value,k)) n=max(0,k)
                    end if
                end if
            end if
            ! 8.5.8.6(3): a starred named constant takes its extent
            ! from the initializer. A dummy's final star has no extent.
            if (n<0.and.constructor(initializer)) then
                if (array_spec_rank(v,dims,form)==1) then
                    if (form==825) n=constructor_extent(v,initializer)
                end if
            end if
            if (n>15) n=-1
        end function
    end function

    pure subroutine record_shape(rule,attributes)
        integer, intent(in) :: rule
        integer(int16), intent(inout) :: attributes
        if (iand(attributes,is_constant)/=0) return
        select case(rule)
        case(820)
            if (iand(attributes,ior(is_allocatable,is_pointer))==0) attributes=ior(attributes,is_assumed_shape)
        case(824,825)
            attributes=ior(attributes,is_assumed_size)
        case(827)
            attributes=ior(attributes,is_assumed_rank)
        end select
    end subroutine

    pure logical function same_name(text,lo,hi,hash,a,b) result(equal)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),a,b
        integer :: k
        equal=.false.
        if (hash(a)/=hash(b).or.hi(a)-lo(a)/=hi(b)-lo(b)) return
        do k=1,hi(a)-lo(a)
            if (folded_code(text(lo(a)+k))/=folded_code(text(lo(b)+k))) return
        end do
        equal=.true.
    end function

    pure function declared_entity(items,s,j) result(ref)
        type(statement), intent(in) :: items(0:)
        integer, intent(in) :: s,j
        type(entity_ref) :: ref
        associate(decl=>items(s)%decl)
            ref=entity_ref(items(s)%scope,s,j,decl%entities(j)%tokens%first,decl%is_procedure)
            ref%attributes=attributes_known
            if (ref%callable) ref%attributes=ior(ref%attributes,is_procedure)
            if (decl%is_parameter) then
                ref%attributes=ior(ref%attributes,is_constant)
                associate(init=>decl%entities(j)%initialization)
                    if (init%first>0) ref%constant_value=span(init%first+1,init%last)
                end associate
            end if
            if (decl%is_pointer) ref%attributes=ior(ref%attributes,is_pointer)
            if (decl%has(attr_allocatable)) ref%attributes=ior(ref%attributes,is_allocatable)
            if (decl%has(attr_optional)) ref%attributes=ior(ref%attributes,is_optional)
            if (decl%has(attr_target)) ref%attributes=ior(ref%attributes,is_target)
            if (decl%has(attr_protected)) ref%attributes=ior(ref%attributes,is_protected)
        end associate
    end function

    ! PRESENT requires the name in the declaring procedure's dummy list.
    ! Consult only that header when indexing an OPTIONAL declaration.
    subroutine mark_optional_dummy(v,items,ref)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        type(entity_ref), intent(inout) :: ref
        type(span) :: group
        integer :: s,t
        s=ref%scope
        if (items(s)%kind/=stmt_function.and.items(s)%kind/=stmt_subroutine) return
        if (items(s)%name==0) return
        group=dummy_arguments(v%text,v%lo,v%hi,items(s)%name+1,v%stmt(s+1))
        do t=group%first+1,group%last-1
            if (.not.same_name(v%text,v%lo,v%hi,v%hash,t,ref%name)) cycle
            ref%attributes=ior(ref%attributes,is_dummy)
            return
        end do
    end subroutine

    ! Index by scope, including slot zero and headerless main programs.
    subroutine argument_lists(text,lo,hi,stmt,items,args)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),stmt(:)
        type(statement), intent(in) :: items(0:)
        type(span), allocatable, intent(out) :: args(:)
        integer :: s
        type(span) :: group
        allocate(args(0:ubound(items,1)))
        do s=1,size(stmt)-1
            if (items(s)%kind /= stmt_function .and. items(s)%kind /= stmt_subroutine) cycle
            if (items(s)%name == 0) cycle
            group = dummy_arguments(text, lo, hi, items(s)%name+1, stmt(s+1))
            if (group%last > group%first + 1) args(s) = span(group%first+1, group%last-1)
        end do
    end subroutine

    ! A procedure can itself be a dummy or a component. Its callability
    ! remains available independently through decl%is_procedure.
    integer function entity_role(text,lo,hi,hash,items,args,ref) result(role)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),hash(:)
        type(entity_ref), intent(in) :: ref
        type(statement), intent(in) :: items(0:)
        type(span), intent(in) :: args(0:)
        integer :: a
        associate(owner=>items(ref%scope), decl=>items(ref%statement)%decl, list=>args(ref%scope))
            if (owner%kind == stmt_type) then
                role=component_role
            else if (decl%is_parameter) then
                role=parameter_role
            else
                role=merge(procedure_role,object_role,ref%callable)
                if (list%first==0) return
                do a=list%first,list%last
                    if (.not.same_name(text,lo,hi,hash,a,ref%name)) cycle
                    role=dummy_role
                    return
                end do
            end if
        end associate
    end function
end module declared_types
