! Entity roles depend on the declaring scope as well as the declaration.
module symbols
    use array_specs, only: array_spec_rank
    use attribute_objects, only: object_list, attribute_object, read_objects
    use type_selectors, only: type_selector, read_selector
    use procedure_headers, only: header_spec, read_procedure_header, dummy_arguments
    use association_syntax, only: use_spec, use_item, read_use, next_use_item, use_name, use_rename, &
                                 import_spec, read_import, isolated_interface, restricts_host, import_none
    use bulk_scanner, only: folded_code, fold_span
    use declarations, only: span, spelling, group_end, declared_names, attr_intrinsic
    use syntax, only: statement
    use expansion, only: occurrence_set, semantic_source, name_hash
    use preprocessing, only: snapshot_id, initial_snapshot
    use flint_statements, only: stmt_assignment, stmt_common, stmt_dimension, stmt_external, stmt_function, &
        stmt_interface, stmt_intrinsic, stmt_subroutine, stmt_type, stmt_use, stmt_import, &
        stmt_target, stmt_allocatable, stmt_pointer
    implicit none
    private
    public :: entity_role, object_role, parameter_role, component_role, dummy_role, procedure_role
    public :: argument_lists, function_header
    public :: local_names, entity_ref, declared_entity, same_name
    public :: declaration_facts, facts_for, declared_shape, declared_rank, type_specification, read_specification
    integer, parameter, public :: unknown=0, whole=1, floating=2, cmplx_type=3, boolean=4, string_type=5, derived=6
    public :: binding_result, binding_map, unbound, data_binding, procedure_binding, intrinsic_binding, &
              indirect_binding, type_binding, ambiguous_binding, opaque_binding, numeric_type, integer_type, real_type
    integer, parameter :: unbound=0, data_binding=1, procedure_binding=2, intrinsic_binding=3, &
                          indirect_binding=4, type_binding=5, ambiguous_binding=6, opaque_binding=7
    integer, parameter, public :: complex_part_binding=8, type_parameter_binding=9
    integer, parameter :: integer_type=-1,real_type=-2
    integer, parameter, public :: projected=1, uncovered=2, unresolved=3, conflicting=4, nonprojectable=5
    ! Identity is relative to one analysis: local scope and declarator
    ! for streaming queries, linked unit and object slot for project queries.
    type binding_result
        integer :: kind=unbound,owner=0,entity=0,numeric=0,declaration=0
    contains
        procedure :: callable
    end type
    type binding_map
        ! Only candidate occurrences need a result. Zero means local lookup.
        type(snapshot_id) :: snapshot=initial_snapshot
        ! A successful projection can have zero sites. Only a default
        ! (local-only) map is independent of the semantic snapshot.
        logical :: linked=.false.
        integer, allocatable :: slot(:)
        type(binding_result), allocatable :: answers(:)
    contains
        procedure :: valid_for
        procedure :: at
        procedure :: project_binding
    end type
    integer, parameter :: object_role=1, parameter_role=2, component_role=3, dummy_role=4, procedure_role=5

    ! References belong to one token stream. A zero statement is a miss;
    ! entity is the one-based declarator, or zero for a type definition.
    type entity_ref
        integer :: scope=0, statement=0, entity=0, name=0
        logical :: callable=.false.
        type(span) :: separate_shape
    end type
    ! Special entries have no ordinary declarator index. Prefix results
    ! are data objects; the function itself is a separate scoped name.
    integer, parameter :: imported_name=-1, prefix_result=-2, attribute_name=-3, function_name=-4
    integer, parameter :: hides_intrinsic=-5, explicit_intrinsic=-6
    ! Borrow token spans from the same view as the entity_ref. The selector
    ! may be an expression; its meaning belongs to the declaring scope.
    type type_specification
        integer :: category=unknown, type_name=0
        type(span) :: selector
        logical :: default_kind=.false., double_precision=.false.
    end type
    type declaration_facts
        type(type_specification) :: spec
        type(span) :: shape
        integer :: rank=-1
    end type
    type binding
        type(entity_ref) :: ref
        integer :: next
    end type

    ! Both the streaming and classified paths use the same scope/name
    ! buckets. Parent links are indexed by scope, never by nesting depth.
    type local_names
        private
        integer, allocatable :: head(:), parent(:)
        ! USE statements are never scopes, so one array can hold both
        ! the head at each scope and the previous USE at each statement.
        integer, allocatable :: wildcard(:)
        ! Zero allows the host, -1 excludes it, positive values link
        ! imported name tokens in entries, separate from local buckets.
        integer, allocatable :: host(:)
        type(binding), allocatable :: entries(:)
        integer :: used=0
    contains
        procedure :: init
        procedure :: enter
        procedure :: leave
        procedure :: declare
        procedure :: build
        procedure :: find
        procedure :: allows_intrinsic
        procedure :: local_function
        procedure :: kind_origin
        procedure :: lookup
        procedure, private :: add
    end type
contains
    pure logical function valid_for(self,view)
        class(binding_map), intent(in) :: self
        type(semantic_source), intent(in) :: view
        valid_for=.not.self%linked
        if (self%linked) valid_for=allocated(view%stmt).and.self%snapshot%matches(view%snapshot)
    end function

    pure subroutine at(self,t,answer,covered)
        class(binding_map), intent(in) :: self
        integer, intent(in) :: t
        type(binding_result), intent(out) :: answer
        logical, intent(out) :: covered
        covered=.false.
        if (.not.allocated(self%slot)) return
        if (t<1.or.t>size(self%slot)) return
        if (self%slot(t)==0) return
        covered=.true.
        answer=self%answers(self%slot(t))
    end subroutine

    ! No local guess here: a repeated argument must have the same known
    ! binding at every use. Never publish a partial answer on failure.
    pure subroutine project_binding(self,hits,answer,status)
        class(binding_map), intent(in) :: self
        type(occurrence_set), intent(in) :: hits
        type(binding_result), intent(out) :: answer
        integer, intent(out) :: status
        type(binding_result) :: first,current
        integer :: i
        logical :: covered
        status=nonprojectable
        if (.not.self%linked.or.hits%opaque.or..not.self%snapshot%matches(hits%snapshot)) return
        if (.not.allocated(hits%tokens)) return
        if (size(hits%tokens)==0) return
        status=projected
        do i=1,size(hits%tokens)
            call self%at(hits%tokens(i),current,covered)
            if (.not.covered) then
                status=uncovered
                return
            end if
            select case(current%kind)
            case (unbound,ambiguous_binding,opaque_binding)
                status=unresolved
            case default
                if (first%kind==unbound) then
                    first=current
                else if (current%kind/=first%kind.or.current%owner/=first%owner.or.current%entity/=first%entity) then
                    if (status==projected) status=conflicting
                end if
            end select
        end do
        if (status==projected) answer=first
    end subroutine

    pure logical function callable(self)
        class(binding_result), intent(in) :: self
        callable=self%kind==procedure_binding.or.self%kind==intrinsic_binding.or.self%kind==indirect_binding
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
        word=spelling(v%text,v%lo,v%hi,a)
        if (word=='type'.or.word=='class') then
            if (b<a+3) return
            if (v%hash(a+2)==0) return
            spec%category=derived
            spec%type_name=a+2
            return
        end if
        spec%category=intrinsic_category(word)
        if (spec%category==unknown) return
        if (word=='double'.or.word=='doubleprecision'.or.word=='doublecomplex') then
            spec%double_precision=.true.
        else if (a==b) then
            spec%default_kind=.true.
        else if (spelling(v%text,v%lo,v%hi,a+1)=='(') then
            params = read_selector(v, a, b)
            if (.not. params%complete) return
            spec%selector = params%kind
            spec%default_kind = params%kind%first == 0
        else if (spec%category == string_type) then
            ! CHARACTER*len supplies only a length.
            spec%default_kind = .true.
        end if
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

    function facts_for(v,items,ref) result(f)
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
            end associate
        end if
        f%rank=declared_rank(v,items,ref,f%shape)
    end function

    integer function declared_rank(v,items,ref,bounds) result(rank)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        type(entity_ref), intent(in) :: ref
        type(span), optional, intent(out) :: bounds
        type(span) :: shape
        logical :: rank_unknown
        rank=-1
        if (ref%callable) return
        if (ref%entity <= 0 .and. ref%entity /= prefix_result .and. ref%separate_shape%first == 0) return
        shape = declared_shape(items, ref, rank_unknown)
        if (present(bounds)) bounds=shape
        if (rank_unknown) return
        if (shape%first == 0) then
            rank = 0
        else
            rank = array_spec_rank(v, shape)
        end if
    end function

    function lookup(self,text,lo,hi,hash,t,owner,host,linked) result(answer)
        class(local_names), intent(in) :: self
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),t,owner
        logical, intent(in) :: host
        type(binding_map), intent(in) :: linked
        type(entity_ref) :: local
        type(binding_result) :: answer
        logical :: covered
        if (host) then
            call linked%at(t,answer,covered)
            if (covered.and.answer%kind/=unbound) return
        end if
        local=self%find(text,lo,hi,hash,t,owner,host)
        if (local%statement==0) return
        answer=binding_result(merge(procedure_binding,data_binding,local%callable),local%scope,local%name, &
                              declaration=local%statement)
    end function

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
        end associate
    end function

    subroutine init(self,n)
        class(local_names), intent(out) :: self
        integer, intent(in) :: n
        allocate(self%head(0:n),self%parent(0:n),self%entries(max(8,n/2)))
        self%head=0
        self%parent=0
    end subroutine

    subroutine enter(self,scope,opening)
        class(local_names), intent(inout) :: self
        integer, intent(inout) :: scope
        integer, intent(in) :: opening
        self%parent(opening)=scope
        scope=opening
    end subroutine

    subroutine leave(self,scope)
        class(local_names), intent(in) :: self
        integer, intent(inout) :: scope
        scope=self%parent(scope)
    end subroutine

    subroutine add(self,hash,ref)
        class(local_names), intent(inout) :: self
        integer, intent(in) :: hash(:)
        type(entity_ref), intent(in) :: ref
        integer :: bucket
        bucket=modulo(ieor(hash(ref%name),ref%scope),size(self%head))
        call append_binding(self, ref, self%head(bucket))
        self%head(bucket)=self%used
    end subroutine

    subroutine append_binding(self, ref, previous)
        class(local_names), intent(inout) :: self
        type(entity_ref), intent(in) :: ref
        integer, intent(in) :: previous
        type(binding), allocatable :: more(:)
        if (self%used==size(self%entries)) then
            allocate(more(2*self%used))
            more(:self%used)=self%entries
            call move_alloc(more,self%entries)
        end if
        self%used=self%used+1
        self%entries(self%used)=binding(ref,previous)
    end subroutine

    ! A single-pass consumer can publish names without retaining all spans.
    subroutine declare(self,text,lo,hi,hash,first,last,scope,s,scratch)
        class(local_names), intent(inout) :: self
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),first,last,scope,s
        integer, intent(out) :: scratch(:)
        integer :: j,count
        logical :: callable
        call declared_names(text,lo,hi,hash,first,last,scratch,count,callable)
        do j=1,count
            call self%add(hash,entity_ref(scope,s,j,scratch(j),callable))
        end do
    end subroutine

    subroutine record_import(self, scope, spec)
        class(local_names), intent(inout) :: self
        integer, intent(in) :: scope
        type(import_spec), intent(in) :: spec
        integer :: t

        if (.not. allocated(self%host)) allocate(self%host(0:ubound(self%parent,1)), source=0)
        if (.not. restricts_host(spec, self%host(scope) /= 0)) then
            self%host(scope) = 0
            return
        end if
        if (spec%mode == import_none .or. self%host(scope) == 0) self%host(scope) = -1
        if (spec%names%first == 0) return
        do t = spec%names%first, spec%names%last, 2
            call append_binding(self, entity_ref(name=t), self%host(scope))
            self%host(scope) = self%used
        end do
    end subroutine record_import

    logical function host_visible(self, scope, text, lo, hi, key) result(visible)
        class(local_names), intent(in) :: self
        integer, intent(in) :: scope, lo(:), hi(:)
        character, intent(in) :: text(:)
        character(*), intent(in) :: key
        integer :: j, t
        character(len(key)) :: candidate

        visible = .true.
        j = self%host(scope)
        if (j == 0) return
        do while (j > 0)
            t = self%entries(j)%ref%name
            if (hi(t)-lo(t) == len_trim(key)) then
                call fold_span(text, lo(t), hi(t), candidate)
                if (candidate == key) return
            end if
            j = self%entries(j)%next
        end do
        visible = .false.
    end function host_visible

    logical function host_token(self, scope, text, lo, hi, hash, t) result(visible)
        class(local_names), intent(in) :: self
        integer, intent(in) :: scope, lo(:), hi(:), hash(:), t
        character, intent(in) :: text(:)
        integer :: j

        visible = .true.
        if (.not. allocated(self%host)) return
        j = self%host(scope)
        if (j == 0) return
        do while (j > 0)
            if (same_name(text, lo, hi, hash, t, self%entries(j)%ref%name)) return
            j = self%entries(j)%next
        end do
        visible = .false.
    end function host_token

    subroutine build(self,items,hash,imports,binding_only)
        class(local_names), intent(out) :: self
        type(statement), intent(in) :: items(0:)
        integer, intent(in) :: hash(:)
        type(semantic_source), optional, intent(in) :: imports
        logical, optional, intent(in) :: binding_only
        integer :: s,j,last,p,a,b,role
        integer :: first_attribute
        logical :: elemental, full
        type(use_spec) :: use_stmt
        type(use_item) :: item
        type(type_specification) :: spec
        full = present(imports)
        if (present(binding_only)) full = full .and. .not. binding_only
        first_attribute = 0
        call self%init(ubound(items,1))
        do s=1,ubound(items,1)
            self%parent(s)=items(s)%scope
            if (allocated(items(s)%decl)) then
                do j=1,size(items(s)%decl%entities)
                    call self%add(hash,declared_entity(items,s,j))
                end do
            else if (items(s)%kind == stmt_type .and. items(s)%name > 0) then
                call self%add(hash,entity_ref(items(s)%scope,s,0,items(s)%name))
            else if (items(s)%kind == stmt_dimension .or. items(s)%kind == stmt_target .or. &
                     items(s)%kind == stmt_allocatable .or. items(s)%kind == stmt_pointer) then
                if (first_attribute == 0) first_attribute = s
            else if (full .and. items(s)%kind == stmt_use) then
                last=imports%stmt(s+1)
                use_stmt = read_use(imports, items(s)%code, last)
                if (use_stmt%wildcard() .and. .not. use_stmt%standard) then
                    if (.not.allocated(self%wildcard)) allocate(self%wildcard(0:ubound(items,1)),source=0)
                    p=items(s)%scope
                    self%wildcard(s)=self%wildcard(p)
                    self%wildcard(p)=s
                end if
                j = use_stmt%list%first
                do while (next_use_item(imports, use_stmt, j, item))
                    if (item%kind /= use_name .and. item%kind /= use_rename) cycle
                    ! A zero statement hides a host declaration even when
                    ! the module providing the local name is unavailable.
                    call self%add(hash, entity_ref(items(s)%scope, 0, imported_name, item%local%first))
                end do
            else if (full) then
                ! Synthetic main scopes have no source statement.
                if (s>=size(imports%stmt)) cycle
                p=items(s)%scope
                a=items(s)%code
                last=imports%stmt(s+1)
                if (a>last) cycle
                select case(items(s)%kind)
                case (stmt_import)
                    call record_import(self, p, read_import(imports, a, last))
                case (stmt_assignment)
                    ! A statement function has the same surface form as
                    ! an array assignment. Either excludes an intrinsic.
                    if (items(s)%parent/=p.or.a+3>last.or.hash(a)==0) cycle
                    if (spelling(imports%text,imports%lo,imports%hi,a+1)/='(') cycle
                    ! Only a list of bare dummy names is possible here.
                    b=a+2
                    do while(b+1<last)
                        if (hash(b)==0) exit
                        b=b+1
                        if (spelling(imports%text,imports%lo,imports%hi,b)/=',') exit
                        b=b+1
                    end do
                    if (b>=last) cycle
                    if (spelling(imports%text,imports%lo,imports%hi,b)/=')') cycle
                    if (spelling(imports%text,imports%lo,imports%hi,b+1)/='=') cycle
                    call self%add(hash,entity_ref(p,s,hides_intrinsic,a))
                case (stmt_function, stmt_subroutine, stmt_interface)
                    b=items(s)%name
                    if (b==0) cycle
                    if (items(p)%kind == stmt_interface) then
                        if (isolated_interface(imports, items(s), s)) &
                            call record_import(self, s, import_spec(mode=import_none))
                        p = items(p)%scope
                    end if
                    ! An external definition is not visible in unrelated
                    ! program units merely because they share a file.
                    if (p==0) p=s
                    if (items(s)%kind == stmt_function) then
                        call self%add(hash,entity_ref(p,s,function_name,b,.true.))
                        call function_header(imports,items(s),s,j,spec,elemental)
                        if (spec%category/=unknown) call self%add(hash,entity_ref(s,s,prefix_result,j))
                    else
                        call self%add(hash,entity_ref(p,s,hides_intrinsic,b))
                    end if
                    if (items(s)%kind == stmt_interface .or. b >= last) cycle
                    if (spelling(imports%text,imports%lo,imports%hi,b+1)/='(') cycle
                    last=group_end(imports%text,imports%lo,imports%hi,b+1,last)-1
                    do j=b+2,last
                        if (hash(j)/=0) call self%add(hash,entity_ref(s,s,hides_intrinsic,j))
                    end do
                case (stmt_external, stmt_common, stmt_intrinsic)
                    role = merge(explicit_intrinsic, hides_intrinsic, items(s)%kind == stmt_intrinsic)
                    j=a+1
                    do while(j<=last)
                        if (spelling(imports%text,imports%lo,imports%hi,j)=='/') then
                            ! Skip the COMMON block name.
                            j=j+1
                            do while(j<=last)
                                if (spelling(imports%text,imports%lo,imports%hi,j)=='/') exit
                                j=j+1
                            end do
                            j=j+1
                            cycle
                        end if
                        if (hash(j)/=0) call self%add(hash,entity_ref(p,s,role,j))
                        if (spelling(imports%text,imports%lo,imports%hi,j)=='(') then
                            j=group_end(imports%text,imports%lo,imports%hi,j,last)
                            if (j==0) exit
                        end if
                        j=j+1
                    end do
                end select
            end if
        end do
        if (first_attribute > 0 .and. present(imports)) call attach_shapes(self, imports, items, first_attribute)
    end subroutine

    ! Attribute statements can precede the type. Wait until the local
    ! buckets are complete and never attach a shape to a host declaration.
    subroutine attach_shapes(self, v, items, first)
        class(local_names), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        integer, intent(in) :: first
        type(object_list) :: objects
        type(attribute_object) :: object
        type(entity_ref) :: ref
        integer :: s, scope

        do s = first, size(v%stmt)-1
            select case (items(s)%kind)
            case (stmt_dimension, stmt_target, stmt_allocatable, stmt_pointer)
                scope = items(s)%scope
                objects = read_objects(v, items(s), s)
                do while (objects%next(v, object))
                    if (object%shape%first == 0) cycle
                    ref = self%find(v%text, v%lo, v%hi, v%hash, object%name, scope, host=.false.)
                    if (ref%statement == 0) ref = entity_ref(scope, s, attribute_name, object%name)
                    ref%separate_shape = object%shape
                    call self%add(v%hash, ref)
                end do
            end select
        end do
    end subroutine attach_shapes

    ! Component lookup stays in its type. Resolve type definitions
    ! separately from objects (e.g. type(t) :: t).
    function find(self,text,lo,hi,hash,t,owner,host,derived,procedures) result(ref)
        class(local_names), intent(in) :: self
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),t,owner
        type(entity_ref) :: ref
        logical, intent(in) :: host
        logical, optional, intent(in) :: derived,procedures
        integer :: p,j
        logical :: types,include_procedures
        types=.false.
        if (present(derived)) types=derived
        include_procedures=.false.
        if (present(procedures)) include_procedures=procedures
        p=owner
        do
            j=self%head(modulo(ieor(hash(t),p),size(self%head)))
            do while(j/=0)
                associate(candidate=>self%entries(j)%ref)
                    if (candidate%scope==p.and.((candidate%entity==0).eqv.types).and. &
                        (candidate%entity>hides_intrinsic.or.include_procedures)) then
                        if (same_name(text,lo,hi,hash,t,candidate%name)) then
                            ref=candidate
                            return
                        end if
                    end if
                end associate
                j=self%entries(j)%next
            end do
            if (.not.host.or.p==0) return
            if (.not. host_token(self, p, text, lo, hi, hash, t)) return
            p=self%parent(p)
        end do
    end function

    ! In a single-file view use only a visible, named specific. Do not
    ! search unrelated program units or guess a generic's specific.
    function local_function(self,v,items,t,scope,target,elemental) result(ref)
        class(local_names), intent(in) :: self
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        integer, intent(in) :: t,scope
        integer, intent(out) :: target
        logical, intent(out) :: elemental
        type(entity_ref) :: ref,proc
        type(type_specification) :: spec
        integer :: s,j,p
        target=0
        elemental=.false.
        proc=self%find(v%text,v%lo,v%hi,v%hash,t,scope,.true.,procedures=.true.)
        if (proc%entity/=function_name) return
        s=proc%statement
        if (items(items(s)%scope)%kind == stmt_interface) return
        ! A generic can share its name with one specific. Declaration
        ! order cannot select the specific on behalf of the caller.
        j=self%head(modulo(ieor(v%hash(t),proc%scope),size(self%head)))
        do while(j/=0)
            associate(other=>self%entries(j)%ref)
                if (other%scope==proc%scope.and.other%entity==hides_intrinsic) then
                    if (items(other%statement)%kind == stmt_interface .and. &
                        same_name(v%text,v%lo,v%hi,v%hash,t,other%name)) return
                end if
            end associate
            j=self%entries(j)%next
        end do
        p=scope
        do while(p/=proc%scope)
            if (allocated(self%wildcard)) then
                if (self%wildcard(p)/=0) return
            end if
            p=self%parent(p)
        end do
        call function_header(v,items(s),s,j,spec,elemental)
        target=s
        ref=self%find(v%text,v%lo,v%hi,v%hash,j,s,.false.)
        if (ref%callable) ref=entity_ref()
    end function

    logical function allows_intrinsic(self,v,items,t,scope,linked) result(ok)
        class(local_names), intent(in) :: self
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        integer, intent(in) :: t,scope
        logical, intent(in) :: linked
        type(entity_ref) :: ref
        integer :: j,p,s,last
        logical :: excluded
        type(use_spec) :: use_stmt
        type(use_item) :: item
        ref=self%find(v%text,v%lo,v%hi,v%hash,t,scope,.true.,procedures=.true.)
        ok=ref%name==0.or.ref%entity==explicit_intrinsic
        if (ref%name==0) then
            ref=self%find(v%text,v%lo,v%hi,v%hash,t,scope,.true.,derived=.true.)
            ok=ref%name==0
            if (linked.or..not.ok.or..not.allocated(self%wildcard)) return
            p=scope
            do
                s=self%wildcard(p)
                do while(s/=0)
                    ! In a local view only an explicit rename can exclude
                    ! the original name from a wildcard import.
                    last=v%stmt(s+1)
                    use_stmt = read_use(v, items(s)%code, last)
                    j = use_stmt%list%first
                    excluded=.false.
                    do while (next_use_item(v, use_stmt, j, item))
                        if (item%kind /= use_rename) cycle
                        if (same_name(v%text, v%lo, v%hi, v%hash, t, item%remote%first)) excluded = .true.
                    end do
                    if (.not.excluded) then
                        ok=.false.
                        return
                    end if
                    s=self%wildcard(s)
                end do
                if (p==0) exit
                if (.not. host_token(self, p, v%text, v%lo, v%hi, v%hash, t)) exit
                p=self%parent(p)
            end do
            return
        end if
        if (.not.ref%callable.or.ref%entity<=0) return
        if (items(ref%statement)%decl%has(attr_intrinsic)) ok = .true.
    end function

    ! Match both selector tokens and literal suffixes (part of a token).
    ! Negative scopes cannot collide with positive linked unit IDs.
    integer function kind_origin(self,v,scope,key) result(origin)
        class(local_names), intent(in) :: self
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: scope
        character(*), intent(in) :: key
        integer :: p,h,j,t
        character(63) :: candidate
        origin=0
        if (len_trim(key)==0.or.index('0123456789',key(:1))/=0) return
        h=name_hash(trim(key))
        p=scope
        do
            origin=-1-p
            j=self%head(modulo(ieor(h,p),size(self%head)))
            do while(j/=0)
                associate(ref=>self%entries(j)%ref)
                    t=ref%name
                    if (ref%scope==p.and.v%hash(t)==h.and.v%hi(t)-v%lo(t)==len_trim(key)) then
                        call fold_span(v%text,v%lo(t),v%hi(t),candidate)
                        if (candidate==key) return
                    end if
                end associate
                j=self%entries(j)%next
            end do
            if (p==0) exit
            if (allocated(self%host)) then
                if (.not. host_visible(self, p, v%text, v%lo, v%hi, key)) return
            end if
            if (allocated(self%wildcard)) then
                if (self%wildcard(p)/=0) return
            end if
            p=self%parent(p)
        end do
    end function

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
end module
