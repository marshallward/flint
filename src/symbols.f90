! Entity roles depend on the declaring scope as well as the declaration.
module symbols
    use bulk_scanner, only: folded_code, fold_span
    use declarations, only: span, spelling, group_end, declared_names
    use syntax, only: statement
    use expansion, only: occurrence_set, semantic_source, name_hash
    use preprocessing, only: snapshot_id, initial_snapshot
    use flint_statements, only: stmt_assignment, stmt_common, stmt_dimension, stmt_external, stmt_function, &
        stmt_interface, stmt_intrinsic, stmt_subroutine, stmt_type, stmt_use
    implicit none
    private
    public :: entity_role, object_role, parameter_role, component_role, dummy_role, procedure_role
    public :: argument_lists, use_head, function_header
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
    end type
    ! Special entries have no ordinary declarator index. Prefix results
    ! are data objects; the function itself is a separate scoped name.
    integer, parameter :: imported_name=-1, prefix_result=-2, prefix_dimension=-3, function_name=-4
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
        integer :: k,j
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
        else if (spec%category==string_type) then
            ! The first positional character selector is LEN. KIND may
            ! precede LEN by keyword or follow a positional length.
            spec%default_kind=.true.
            if (spelling(v%text,v%lo,v%hi,a+1)/='(') return
            k=a+2
            do while(k<b)
                j=k
                do while(j<b)
                    select case(spelling(v%text,v%lo,v%hi,j))
                    case (',')
                        exit
                    case ('(','[','(/')
                        j=group_end(v%text,v%lo,v%hi,j,b-1)
                        if (j==0) return
                    end select
                    j=j+1
                end do
                if (k+2<j.and.spelling(v%text,v%lo,v%hi,k+1)=='=') then
                    if (spelling(v%text,v%lo,v%hi,k)=='kind') then
                        spec%selector=span(k+2,j-1)
                        spec%default_kind=.false.
                        return
                    end if
                else if (k>a+2) then
                    spec%selector=span(k,j-1)
                    spec%default_kind=.false.
                    return
                end if
                k=j+1
            end do
        else if (spelling(v%text,v%lo,v%hi,a+1)=='(') then
            k=a+2
            if (k+2<b) then
                if (spelling(v%text,v%lo,v%hi,k)=='kind'.and.spelling(v%text,v%lo,v%hi,k+1)=='=') k=k+2
            end if
            if (k<b) spec%selector=span(k,b-1)
        end if
    end function

    ! Only a top-level prefix supplies the type. Skip whole
    ! selector and dummy lists so names like RESULT cannot be mistaken
    ! for a suffix. The result token belongs to the function's scope.
    subroutine function_header(v,item,s,result_name,spec,elemental)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: item
        integer, intent(in) :: s
        integer, intent(out) :: result_name
        type(type_specification), intent(out) :: spec
        logical, intent(out) :: elemental
        integer :: j,b,last
        character(16) :: key
        result_name=item%name
        elemental=.false.
        if (result_name==0) return
        j=item%code
        do while(j<item%name-1)
            key=spelling(v%text,v%lo,v%hi,j)
            b=j
            if (key=='elemental') elemental=.true.
            if (intrinsic_category(key)/=unknown.or.key=='type'.or.key=='class') then
                if (key=='double') b=j+1
                if (spelling(v%text,v%lo,v%hi,j+1)=='*') b=min(j+2,item%name-2)
                if (spelling(v%text,v%lo,v%hi,j+1)=='(') then
                    b=group_end(v%text,v%lo,v%hi,j+1,item%name-2)
                    if (b==0) return
                end if
                spec=read_specification(v,j,b)
            end if
            j=b+1
        end do
        last=v%stmt(s+1)
        j=item%name+1
        do while(j<=last)
            key=spelling(v%text,v%lo,v%hi,j)
            if (key=='(') then
                j=group_end(v%text,v%lo,v%hi,j,last)
                if (j==0) return
            else if (key=='result'.and.j+3<=last) then
                if (spelling(v%text,v%lo,v%hi,j+1)=='('.and.v%hash(j+2)/=0.and. &
                    spelling(v%text,v%lo,v%hi,j+3)==')') result_name=j+2
                return
            end if
            j=j+1
        end do
    end subroutine

    ! Binding only needs the presence of array syntax, even for assumed
    ! rank. Avoid reading the type or counting dimensions on that path.
    function declared_shape(v,items,ref,rank_unknown) result(shape)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        type(entity_ref), intent(in) :: ref
        logical, optional, intent(out) :: rank_unknown
        type(span) :: shape
        integer :: a,b,j
        if (present(rank_unknown)) rank_unknown=.false.
        if (ref%entity<=0) return
        associate(d=>items(ref%statement)%decl)
            a=ref%name+1
            b=d%entities(ref%entity)%tokens%last
            if (a<=b) then
                if (spelling(v%text,v%lo,v%hi,a)=='(') then
                    shape=span(a,group_end(v%text,v%lo,v%hi,a,b))
                    return
                end if
            end if
            do j=1,size(d%attributes)
                a=d%attributes(j)%first
                select case(spelling(v%text,v%lo,v%hi,a))
                case ('dimension')
                    shape=span(a+1,d%attributes(j)%last)
                    if (present(rank_unknown)) rank_unknown=.false.
                case ('rank')
                    if (present(rank_unknown)) rank_unknown=.true.
                end select
            end do
        end associate
    end function

    function facts_for(v,items,ref) result(f)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        type(entity_ref), intent(in) :: ref
        type(declaration_facts) :: f
        integer :: t
        logical :: elemental
        if (ref%entity==prefix_result.or.ref%entity==prefix_dimension) then
            call function_header(v,items(ref%scope),ref%scope,t,f%spec,elemental)
            if (ref%entity==prefix_result) f%rank=0
            return
        end if
        if (ref%entity<=0) return
        associate(s=>items(ref%statement)%decl%spec)
            f%spec=read_specification(v,s%first,s%last)
        end associate
        f%rank=declared_rank(v,items,ref,f%shape)
    end function

    integer function declared_rank(v,items,ref,bounds) result(rank)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        type(entity_ref), intent(in) :: ref
        type(span), optional, intent(out) :: bounds
        type(span) :: shape
        integer :: a,b,j,level
        logical :: rank_unknown
        rank=-1
        if (ref%callable.or.ref%entity<=0) return
        shape=declared_shape(v,items,ref,rank_unknown)
        if (present(bounds)) bounds=shape
        if (rank_unknown) return
        a=shape%first
        b=shape%last
        if (a==0) then
            rank=0
            return
        end if
        if (a+1>=b) return
        select case(spelling(v%text,v%lo,v%hi,a+1))
        case ('..','.')
            return
        end select
        level=0
        rank=1
        do j=a+1,b-1
            select case(spelling(v%text,v%lo,v%hi,j))
            case ('(','[','(/')
                level=level+1
            case (')',']','/)')
                level=level-1
            case (',')
                if (level==0) rank=rank+1
            end select
        end do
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
        type(binding), allocatable :: more(:)
        integer :: bucket
        if (self%used==size(self%entries)) then
            allocate(more(2*self%used))
            more(:self%used)=self%entries
            call move_alloc(more,self%entries)
        end if
        bucket=modulo(ieor(hash(ref%name),ref%scope),size(self%head))
        self%used=self%used+1
        self%entries(self%used)=binding(ref,self%head(bucket))
        self%head(bucket)=self%used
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

    ! The local spellings in an explicit USE list hide host declarations
    ! even when the module is unavailable. Intrinsic modules have no
    ! project provider, but still introduce explicit local names.
    subroutine use_head(v,first,finish,module_token,list,all_names,standard)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: first,finish
        integer, intent(out) :: module_token,list
        logical, intent(out) :: all_names
        logical, optional, intent(out) :: standard
        integer :: t
        logical :: intrinsic
        module_token=0
        list=finish+1
        all_names=.false.
        if (present(standard)) standard=.false.
        intrinsic=.false.
        t=first+1
        if (t>finish) return
        if (spelling(v%text,v%lo,v%hi,t)==',') then
            if (t+2>finish) return
            intrinsic=spelling(v%text,v%lo,v%hi,t+1)=='intrinsic'
            t=t+2
        end if
        if (spelling(v%text,v%lo,v%hi,t)=='::') t=t+1
        if (t>finish) return
        if (v%hash(t)==0) return
        ! Without NON_INTRINSIC or a selected provider, standard modules
        ! cannot supply a conflicting generic for the supported intrinsics.
        if (present(standard)) then
            if (spelling(v%text,v%lo,v%hi,first+1)/=',') then
                select case(spelling(v%text,v%lo,v%hi,t))
                case ('iso_c_binding','iso_fortran_env','ieee_arithmetic','ieee_exceptions','ieee_features')
                    standard=.true.
                end select
            end if
        end if
        if (.not.intrinsic) module_token=t
        list=t+2
        if (list<finish) then
            if (spelling(v%text,v%lo,v%hi,list)=='only'.and.spelling(v%text,v%lo,v%hi,list+1)==':') then
                list=list+2
                return
            end if
        end if
        all_names=.not.intrinsic
    end subroutine

    subroutine build(self,items,hash,imports)
        class(local_names), intent(out) :: self
        type(statement), intent(in) :: items(0:)
        integer, intent(in) :: hash(:)
        type(semantic_source), optional, intent(in) :: imports
        integer :: s,j,m,last,p,a,b,role
        logical :: wildcard,standard,elemental
        type(type_specification) :: spec
        type(entity_ref) :: prior
        call self%init(ubound(items,1))
        do s=1,ubound(items,1)
            self%parent(s)=items(s)%scope
            if (allocated(items(s)%decl)) then
                do j=1,size(items(s)%decl%entities)
                    call self%add(hash,declared_entity(items,s,j))
                end do
            else if (items(s)%kind == stmt_type .and. items(s)%name > 0) then
                call self%add(hash,entity_ref(items(s)%scope,s,0,items(s)%name))
            else if (present(imports) .and. items(s)%kind == stmt_use) then
                last=imports%stmt(s+1)
                call use_head(imports,items(s)%code,last,m,j,wildcard,standard)
                if (wildcard.and..not.standard) then
                    if (.not.allocated(self%wildcard)) allocate(self%wildcard(0:ubound(items,1)),source=0)
                    p=items(s)%scope
                    self%wildcard(s)=self%wildcard(p)
                    self%wildcard(p)=s
                end if
                do while(j<=last)
                    if (hash(j)/=0) then
                        ! A zero statement stops local lookup without
                        ! manufacturing a declarator for the imported name.
                        call self%add(hash,entity_ref(items(s)%scope,0,imported_name,j))
                        if (j+2<=last) then
                            if (spelling(imports%text,imports%lo,imports%hi,j+1)=='=>') j=j+2
                        end if
                    end if
                    j=j+1
                end do
            else if (present(imports)) then
                ! Synthetic main scopes have no source statement.
                if (s>=size(imports%stmt)) cycle
                p=items(s)%scope
                a=items(s)%code
                last=imports%stmt(s+1)
                if (a>last) cycle
                select case(items(s)%kind)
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
                    if (items(p)%kind == stmt_interface) p = items(p)%scope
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
                case (stmt_external, stmt_dimension, stmt_common, stmt_intrinsic)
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
                        if (hash(j)/=0) then
                            if (items(p)%kind == stmt_function .and. items(s)%kind == stmt_dimension) then
                                prior=self%find(imports%text,imports%lo,imports%hi,hash,j,p,.false.)
                                if (prior%entity==prefix_result) then
                                    prior%entity=prefix_dimension
                                    call self%add(hash,prior)
                                end if
                            end if
                            call self%add(hash,entity_ref(p,s,role,j))
                        end if
                        if (spelling(imports%text,imports%lo,imports%hi,j)=='(') then
                            j=group_end(imports%text,imports%lo,imports%hi,j,last)
                            if (j==0) exit
                        end if
                        j=j+1
                    end do
                end select
            end if
        end do
    end subroutine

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
        integer :: j,p,s,m,last
        logical :: wildcard,excluded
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
                    call use_head(v,items(s)%code,last,m,j,wildcard)
                    excluded=.false.
                    do while(j+2<=last)
                        if (spelling(v%text,v%lo,v%hi,j+1)=='=>') then
                            if (same_name(v%text,v%lo,v%hi,v%hash,t,j+2)) excluded=.true.
                        end if
                        j=j+1
                    end do
                    if (.not.excluded) then
                        ok=.false.
                        return
                    end if
                    s=self%wildcard(s)
                end do
                if (p==0) exit
                p=self%parent(p)
            end do
            return
        end if
        if (.not.ref%callable.or.ref%entity<=0) return
        associate(attrs=>items(ref%statement)%decl%attributes)
            do j=1,size(attrs)
                if (spelling(v%text,v%lo,v%hi,attrs(j)%first)=='intrinsic') ok=.true.
            end do
        end associate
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
        integer :: s,name,finish
        allocate(args(0:ubound(items,1)))
        do s=1,size(stmt)-1
            if (items(s)%kind /= stmt_function .and. items(s)%kind /= stmt_subroutine) cycle
            name=items(s)%name
            if (name==0.or.name>=stmt(s+1)) cycle
            if (spelling(text,lo,hi,name+1)/='(') cycle
            finish=group_end(text,lo,hi,name+1,stmt(s+1))
            if (finish>name+2) args(s)=span(name+2,finish-1)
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
