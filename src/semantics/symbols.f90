! Scope-local name indexing, association visibility and lookup.
module symbols
    use flint_statements, only: stmt_implicit,stmt_include
    use array_characteristics, only: unknown_bound
    use flint_statements, only: stmt_submodule
    use flint_statements, only: stmt_volatile,stmt_asynchronous
    use declarations, only: attr_volatile,attr_asynchronous
    use declared_types, only: declaration_lookup, is_protected
    use flint_statements, only: stmt_protected, stmt_codimension
    use kind_queries, only: kind_query, read_query
    use intrinsic_catalog, only: procedures, kind_check, module_function
    use flint_processor, only: processor_model, decimal_kind
    use procedure_interfaces, only: procedure_interface, read_interface
    use type_facts, only: kind_explicit, type_fact, selector
    use header_syntax, only: header_spec, read_header
    use flint_statements, only: stmt_procedure, stmt_intent
    use declared_types, only: is_input, read_intent, intent_in, is_procedure
    use declared_types, only: is_constant, is_pointer, is_optional, is_allocatable, is_target, mark_optional_dummy
    use scope_syntax, only: statement_dummy_end
    use intrinsic_modules, only: intrinsic_module, parameter_id
    use declared_types, only: function_header, entity_ref, declared_entity, prefix_result, &
        declaration_facts, facts_for, type_specification, unknown, whole
    use binding_maps, only: binding_result, binding_map, unbound, data_binding, procedure_binding
    use attribute_objects, only: object_list, attribute_object, read_objects
    use association_syntax, only: assignment_generic
    use specification_syntax, only: next_parameter
    use association_syntax, only: use_spec, use_item, read_use, next_use_item, use_name, use_rename, use_generic, &
                                 import_spec, read_import, isolated_interface, restricts_host, import_none
    use bulk_scanner, only: fold_span
    use declarations, only: spelling, group_end, declared_names, attr_intrinsic, span, same_name
    use syntax, only: statement
    use semantic_views, only: semantic_source, name_hash
    use flint_statements, only: stmt_assignment, stmt_common, stmt_dimension, stmt_external, stmt_function, &
        stmt_interface, stmt_intrinsic, stmt_subroutine, stmt_type, stmt_use, stmt_import, stmt_module, &
        stmt_target, stmt_allocatable, stmt_pointer, stmt_parameter, stmt_optional
    implicit none
    private
    public :: local_names
    ! Special entries have no ordinary declarator index. Prefix results
    ! are data objects; the function itself is a separate scoped name.
    integer, parameter :: imported_name=-1, attribute_name=-3, function_name=-4
    integer, parameter :: hides_intrinsic=-5, explicit_intrinsic=-6
    type binding
        type(entity_ref) :: ref
        integer :: next
    end type

    ! Both the streaming and classified paths use the same scope/name
    ! buckets. Parent links are indexed by scope, never by nesting depth.
    type, extends(declaration_lookup) :: local_names
        private
        type(processor_model), public :: processor
        integer, allocatable :: head(:), parent(:)
        ! USE statements are never scopes, so one array can hold both
        ! the head at each scope and the previous USE at each statement.
        integer, allocatable :: wildcard(:)
        integer, allocatable :: local_use(:)
        ! Scope heads and statement links share one table. Only typed
        ! views need IMPLICIT rules and potential implicit data names.
        integer, allocatable :: implicit_links(:)
        ! Scope to ASSIGNMENT(=) interface. Negative means incomplete visibility.
        integer, allocatable :: assignments(:)
        logical :: standard_use=.false., local_env=.false., local_c=.false., local_ieee=.false.
        ! Zero allows the host, -1 excludes it, positive values link
        ! imported name tokens in entries, separate from local buckets.
        integer, allocatable :: host(:)
        type(binding), allocatable :: entries(:)
        type(procedure_interface), allocatable :: interfaces(:)
        integer :: used=0
    contains
        procedure :: init
        procedure :: enter
        procedure :: leave
        procedure :: declare
        procedure :: build
        procedure :: find
        procedure :: implicit_source
        procedure :: allows_intrinsic
        procedure :: specification_value
        procedure :: module_parameter
        procedure :: local_function
        procedure :: specific_result
        procedure :: local_specific
        procedure :: assignment_interface
        procedure :: specifics
        procedure :: signature
        procedure :: kind_origin
        procedure :: resolve_selector
        procedure :: query_value
        procedure :: lookup
        procedure, private :: add
    end type
contains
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

    subroutine build(self,items,hash,imports,binding_only,linked,processor)
        class(local_names), intent(out) :: self
        type(statement), intent(in) :: items(0:)
        integer, intent(in) :: hash(:)
        type(semantic_source), optional, intent(in) :: imports
        logical, optional, intent(in) :: binding_only,linked
        type(processor_model), optional, intent(in) :: processor
        integer :: s,j,last,p,a,b,role
        integer :: first_attribute
        type(entity_ref) :: declared
        type(procedure_interface), allocatable :: interfaces(:)
        logical :: elemental, full, direct
        type(use_spec) :: use_stmt
        type(use_item) :: item
        type(type_specification) :: spec
        full = present(imports)
        direct = .true.
        if (present(linked)) direct = .not.linked
        if (present(binding_only)) full = full .and. .not. binding_only
        first_attribute = 0
        call self%init(ubound(items,1))
        if (present(processor)) self%processor=processor
        do s=1,ubound(items,1)
            self%parent(s)=items(s)%scope
            if (allocated(items(s)%decl)) then
                do j=1,size(items(s)%decl%entities)
                    declared=declared_entity(items,s,j)
                    declared%unstable=items(s)%decl%has(attr_volatile).or.items(s)%decl%has(attr_asynchronous)
                    if (full.and.iand(declared%attributes,is_optional)/=0) call mark_optional_dummy(imports,items,declared)
                    call self%add(hash,declared)
                end do
            else if (items(s)%kind == stmt_type .and. items(s)%name > 0) then
                call self%add(hash,entity_ref(items(s)%scope,s,0,items(s)%name))
            else if (items(s)%kind == stmt_dimension .or. items(s)%kind == stmt_target .or. items(s)%kind==stmt_codimension.or. &
                     items(s)%kind == stmt_allocatable .or. items(s)%kind == stmt_pointer .or. &
                     items(s)%kind == stmt_common .or. items(s)%kind == stmt_parameter .or. &
                     items(s)%kind==stmt_volatile.or.items(s)%kind==stmt_asynchronous.or. &
                     items(s)%kind == stmt_optional .or. items(s)%kind == stmt_intent.or.items(s)%kind==stmt_protected) then
                if (first_attribute == 0) first_attribute = s
            else if (full .and. items(s)%kind == stmt_use) then
                last=imports%stmt(s+1)
                use_stmt = read_use(imports, items(s)%code, last)
                if (use_stmt%wildcard()) call link_implicit(s)
                if (direct.and.use_stmt%module_token/=0) then
                    if (.not.allocated(self%local_use)) allocate(self%local_use(0:ubound(items,1)),source=0)
                    self%standard_use=self%standard_use.or.use_stmt%standard
                    p=items(s)%scope
                    self%local_use(s)=self%local_use(p)
                    self%local_use(p)=s
                end if
                if (use_stmt%wildcard() .and. .not. use_stmt%standard) then
                    if (.not.allocated(self%wildcard)) allocate(self%wildcard(0:ubound(items,1)),source=0)
                    p=items(s)%scope
                    self%wildcard(s)=self%wildcard(p)
                    self%wildcard(p)=s
                end if
                j = use_stmt%list%first
                do while (next_use_item(imports, use_stmt, j, item))
                    if (item%kind==use_generic) then
                        if (assignment_generic(imports,item%local%first,item%local%last)) then
                            if (.not.allocated(self%assignments)) allocate(self%assignments(0:ubound(items,1)),source=0)
                            self%assignments(items(s)%scope)=-1
                        end if
                    end if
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
                case(stmt_implicit,stmt_include)
                    call link_implicit(s)
                case (stmt_module)
                    if (.not.direct.or.items(s)%name==0) cycle
                    select case(spelling(imports%text,imports%lo,imports%hi,items(s)%name))
                    case ('iso_fortran_env')
                        self%local_env=.true.
                    case ('iso_c_binding')
                        self%local_c=.true.
                    case ('ieee_arithmetic')
                        self%local_ieee=.true.
                    end select
                case (stmt_import)
                    call record_import(self, p, read_import(imports, a, last))
                case (stmt_assignment)
                    ! A classified assignment with a bare name on the
                    ! left supplies data evidence. Never infer a declaration
                    ! site from a use or from a statement function.
                    if (hash(a)/=0.and.a+1<last) then
                        if (spelling(imports%text,imports%lo,imports%hi,a+1)=='=') then
                            declared=self%find(imports%text,imports%lo,imports%hi,hash,a,p,.true.,procedures=.true.)
                            if (declared%name==0) call link_implicit(s)
                            cycle
                        end if
                    end if
                    ! A statement function has the same surface form as
                    ! an array assignment. Either excludes an intrinsic.
                    if (items(s)%parent/=p) cycle
                    if (statement_dummy_end(imports,items(s),s)==0) cycle
                    call self%add(hash,entity_ref(p,s,hides_intrinsic,a))
                case (stmt_function, stmt_subroutine, stmt_interface)
                    if (items(s)%kind==stmt_interface.and.last==a+4) then
                        if (assignment_generic(imports,a+1,last)) then
                            if (.not.allocated(self%assignments)) allocate(self%assignments(0:ubound(items,1)),source=0)
                            self%assignments(p)=merge(s,-1,self%assignments(p)==0)
                        end if
                    end if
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
                case (stmt_external, stmt_intrinsic)
                    if (items(s)%kind==stmt_external.and.first_attribute==0) first_attribute=s
                    role = merge(explicit_intrinsic, hides_intrinsic, items(s)%kind == stmt_intrinsic)
                    j=a+1
                    do while(j<=last)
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
        if (first_attribute > 0 .and. present(imports)) call attach_attributes(self, imports, items, first_attribute)
        if (full.and.direct) then
            ! A bound inquiry during capture must never search a partially
            ! populated table. Publish all interfaces in one move.
            allocate(interfaces(count(items%kind==stmt_function.or.items%kind==stmt_subroutine)))
            j=0
            do s=1,size(imports%stmt)-1
                if (items(s)%kind/=stmt_function.and.items(s)%kind/=stmt_subroutine) cycle
                j=j+1
                call read_interface(imports,items,s,interfaces(j),self)
                if (.not.allocated(interfaces(j)%dummy)) cycle
                do p=1,size(interfaces(j)%dummy)
                    associate(f=>interfaces(j)%dummy(p)%declared)
                        if (f%kind_form==kind_explicit) f%kind_owner=self%kind_origin(imports,s,f%kind)
                        call f%resolve_kind(self%processor)
                        if (allocated(interfaces(j)%dummy(p)%query)) then
                            f%kind_value=self%query_value(imports,items,s,interfaces(j)%dummy(p)%query,0)
                        end if
                        if (f%kind_owner<0) call self%resolve_selector(imports,items,f)
                        if (f%type_name/=0) then
                            declared=self%find(imports%text,imports%lo,imports%hi,hash,f%type_name,s,.true.,derived=.true.)
                            f%definition=declared%statement
                        end if
                    end associate
                end do
            end do
            call move_alloc(interfaces,self%interfaces)
        end if
    contains
        subroutine link_implicit(j)
            integer, intent(in) :: j
            integer :: owner
            owner=items(j)%scope
            if (owner==0) return
            if (.not.allocated(self%implicit_links)) allocate(self%implicit_links(0:ubound(items,1)),source=0)
            self%implicit_links(j)=self%implicit_links(owner)
            self%implicit_links(owner)=j
        end subroutine
    end subroutine

    integer function implicit_source(self,i) result(s)
        class(local_names), intent(in) :: self
        integer, intent(in) :: i
        s=0
        if (allocated(self%implicit_links)) s=self%implicit_links(i)
    end function

    integer function specification_value(self,v,items,scope,t,values) result(x)
        class(local_names), target, intent(in) :: self
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        integer, intent(in) :: scope,t,values(:)
        integer :: target,parent
        type(procedure_interface), pointer :: sig
        x=unknown_bound
        if (.not.allocated(self%interfaces)) return
        target=self%local_specific(v,items,t,scope,stmt_function)
        if (target<=0.or.target==scope) return
        parent=items(target)%scope
        if (items(parent)%kind/=stmt_module.and.items(parent)%kind/=stmt_submodule) return
        sig=>self%signature(target)
        if (associated(sig)) x=sig%integer_result(values)
    end function

    function signature(self,target) result(sig)
        class(local_names), target, intent(in) :: self
        integer, intent(in) :: target
        type(procedure_interface), pointer :: sig
        integer :: lo,hi,mid
        nullify(sig)
        if (.not.allocated(self%interfaces)) return
        lo=1
        hi=size(self%interfaces)
        do while(lo<=hi)
            mid=lo+(hi-lo)/2
            if (self%interfaces(mid)%opening==target) then
                sig=>self%interfaces(mid)
                return
            else if (self%interfaces(mid)%opening<target) then
                lo=mid+1
            else
                hi=mid-1
            end if
        end do
    end function

    ! Attribute statements can precede the type. Wait until the local
    ! buckets are complete and never attach a shape to a host declaration.
    subroutine attach_attributes(self, v, items, first)
        class(local_names), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        integer, intent(in) :: first
        type(object_list) :: objects
        type(attribute_object) :: object
        type(entity_ref) :: ref
        type(span) :: value
        integer :: s, scope, i, t

        do s = first, size(v%stmt)-1
            scope = items(s)%scope
            select case (items(s)%kind)
            case (stmt_external)
                do t=items(s)%code+1,v%stmt(s+1)
                    if (v%hash(t)==0) cycle
                    ref=self%find(v%text,v%lo,v%hi,v%hash,t,scope,host=.false.)
                    if (ref%entity<=0.or.ref%callable) cycle
                    ref%callable=.true.
                    ref%attributes=ior(ref%attributes,is_procedure)
                    call self%add(v%hash,ref)
                end do
            case (stmt_parameter)
                i=items(s)%code
                do while (next_parameter(v,i,v%stmt(s+1),t,value))
                    ref=self%find(v%text,v%lo,v%hi,v%hash,t,scope,host=.false.)
                    if (ref%entity<=0) cycle
                    ref%attributes=ior(ref%attributes,is_constant)
                    ref%constant_value=value
                    call self%add(v%hash,ref)
                end do
            case (stmt_optional,stmt_intent,stmt_protected,stmt_volatile,stmt_asynchronous)
                i=items(s)%code+1
                if (items(s)%kind==stmt_intent) then
                    if (i+3>v%stmt(s+1)) cycle
                    if (read_intent(v,i+1,v%stmt(s+1))/=intent_in) cycle
                    i=i+3
                end if
                do t=i,v%stmt(s+1)
                    if (v%hash(t)==0) cycle
                    ref=self%find(v%text,v%lo,v%hi,v%hash,t,scope,host=.false.)
                    if (ref%entity<=0) cycle
                    if (items(s)%kind==stmt_volatile.or.items(s)%kind==stmt_asynchronous) then
                        ref%unstable=.true.
                    else if (items(s)%kind==stmt_protected) then
                        ref%attributes=ior(ref%attributes,is_protected)
                    else if (items(s)%kind==stmt_optional) then
                        ref%attributes=ior(ref%attributes,is_optional)
                        call mark_optional_dummy(v,items,ref)
                    else
                        ref%attributes=ior(ref%attributes,is_input)
                    end if
                    call self%add(v%hash,ref)
                end do
            case (stmt_dimension, stmt_target, stmt_allocatable, stmt_pointer, stmt_common,stmt_codimension)
                objects = read_objects(v, items(s), s)
                do while (objects%next(v, object))
                    if (object%shape%first == 0.and.object%coshape%first==0) then
                        if (items(s)%kind == stmt_common) call self%add(v%hash, entity_ref(scope,s,hides_intrinsic,object%name))
                        if (items(s)%kind/=stmt_allocatable.and.items(s)%kind/=stmt_pointer.and.items(s)%kind/=stmt_target) cycle
                    end if
                    ref = self%find(v%text, v%lo, v%hi, v%hash, object%name, scope, host=.false.)
                    if (ref%statement==0.and.object%shape%first==0) cycle
                    if (ref%statement == 0) ref = entity_ref(scope, s, attribute_name, object%name)
                    if (object%shape%first/=0) ref%separate_shape = object%shape
                    if (object%coshape%first/=0) ref%separate_coshape=object%coshape
                    if (items(s)%kind==stmt_allocatable) ref%attributes=ior(ref%attributes,is_allocatable)
                    if (items(s)%kind==stmt_pointer) ref%attributes=ior(ref%attributes,is_pointer)
                    if (items(s)%kind==stmt_target) ref%attributes=ior(ref%attributes,is_target)
                    call self%add(v%hash, ref)
                end do
            end select
        end do
    end subroutine attach_attributes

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

    ! Without a project, consult only direct standard USEs. A local
    ! nonintrinsic module takes precedence unless INTRINSIC was written.
    integer function module_parameter(self,v,items,t,scope,opening,selector_name,procedure_only) result(id)
        logical, optional, intent(in) :: procedure_only
        character(*), optional, intent(in) :: selector_name
        class(local_names), intent(in) :: self
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        integer, intent(in) :: t,scope
        integer, intent(out) :: opening
        type(use_spec) :: spec
        type(use_item) :: item
        type(entity_ref) :: ref
        integer :: p,s,j,remote,candidate,origin
        character(63) :: local
        logical :: named,explicit
        character(16) :: provider
        character(32) :: key
        id=0
        opening=0
        if (.not.self%standard_use) return
        if (present(selector_name)) then
            local=selector_name
            origin=self%kind_origin(v,scope,local,ref)
        else
            local=selector(v,v%lo(t),v%hi(t))
            if (local=='') return
            ref=self%find(v%text,v%lo,v%hi,v%hash,t,scope,.true.,procedures=.true.)
        end if
        p=scope
        do
            named=ref%scope==p.and.ref%name/=0
            if (named.and.ref%entity/=imported_name) return
            if (allocated(self%wildcard)) then
                if (self%wildcard(p)/=0) return
            end if
            s=self%local_use(p)
            do while(s/=0)
                spec=read_use(v,items(s)%code,v%stmt(s+1))
                s=self%local_use(s)
                ! ONLY entries already have a local name in the scope index.
                if (spec%only/=0.and..not.named) cycle
                remote=merge(-1,0,spec%wildcard())
                explicit=.false.
                j=spec%list%first
                do while(next_use_item(v,spec,j,item))
                    if (item%kind/=use_name.and.item%kind/=use_rename) cycle
                    if (local==selector(v,v%lo(item%local%first),v%hi(item%local%first))) then
                        remote=item%remote%first
                        explicit=.true.
                        exit
                    end if
                    if (local==selector(v,v%lo(item%remote%first),v%hi(item%remote%first))) remote=0
                end do
                if (remote==0) cycle
                provider=spelling(v%text,v%lo,v%hi,spec%module_token)
                if (spec%preference/=intrinsic_module) then
                    if (self%local_env.and.provider=='iso_fortran_env') provider=''
                    if (self%local_c.and.provider=='iso_c_binding') provider=''
                    if (self%local_ieee.and.provider=='ieee_arithmetic') provider=''
                end if
                candidate=0
                key=''
                if (remote<0) then
                    if (len_trim(local)<=len(key)) key=local
                else if (spec%standard.and.v%hi(remote)-v%lo(remote)<=len(key)) then
                    call fold_span(v%text,v%lo(remote),v%hi(remote),key)
                end if
                if (spec%standard) then
                    if (present(procedure_only)) then
                        if (procedure_only) candidate=module_function(provider,key)
                    else
                        candidate=parameter_id(provider,key)
                    end if
                end if
                if (candidate==0.and..not.explicit) cycle
                opening=p
                ! An opaque explicit import can conflict with a known one.
                if (candidate==0.or.(id/=0.and.id/=candidate)) then
                    id=0
                    return
                end if
                id=candidate
            end do
            if (id/=0.or.p==0.or.named) return
            if (allocated(self%host)) then
                if (.not.host_visible(self,p,v%text,v%lo,v%hi,local)) return
            end if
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
        type(entity_ref) :: ref
        target=self%local_specific(v,items,t,scope,stmt_function)
        ref=self%specific_result(v,items,target,elemental)
    end function

    function specific_result(self,v,items,target,elemental) result(ref)
        class(local_names), intent(in) :: self
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        integer, intent(in) :: target
        logical, intent(out) :: elemental
        type(entity_ref) :: ref
        type(type_specification) :: spec
        integer :: j
        elemental=.false.
        if (target==0) return
        call function_header(v,items(target),target,j,spec,elemental)
        ref=self%find(v%text,v%lo,v%hi,v%hash,j,target,.false.)
        ! A procedure pointer can itself be the declared result.
        if (ref%callable.and.iand(ref%attributes,is_pointer)==0) ref=entity_ref()
    end function

    integer function local_specific(self,v,items,t,scope,kind,candidates) result(target)
        class(local_names), intent(in) :: self
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        integer, intent(in) :: t,scope,kind
        integer, allocatable, optional, intent(out) :: candidates(:)
        type(entity_ref) :: proc
        integer :: s,j,p
        target=0
        proc=self%find(v%text,v%lo,v%hi,v%hash,t,scope,.true.,procedures=.true.)
        s=proc%statement
        if (s==0.or.proc%name/=items(s)%name) return
        if (items(s)%kind/=stmt_interface.and.items(s)%kind/=kind) return
        p=scope
        do while(p/=proc%scope)
            if (allocated(self%wildcard)) then
                if (self%wildcard(p)/=0) return
            end if
            p=self%parent(p)
        end do
        ! A generic can share its name with one specific. Declaration
        ! order cannot select the specific on behalf of the caller.
        j=self%head(modulo(ieor(v%hash(t),proc%scope),size(self%head)))
        do while(j/=0)
            associate(other=>self%entries(j)%ref)
                if (other%scope==proc%scope.and.other%entity==hides_intrinsic) then
                    if (items(other%statement)%kind == stmt_interface .and. &
                        same_name(v%text,v%lo,v%hi,v%hash,t,other%name)) then
                        if (present(candidates)) call self%specifics(v,items,other%statement,kind,candidates)
                        return
                    end if
                end if
            end associate
            j=self%entries(j)%next
        end do
        if (proc%entity/=merge(function_name,hides_intrinsic,kind==stmt_function)) return
        if (items(s)%kind/=kind) return
        p=items(s)%scope
        if (items(p)%kind==stmt_interface) then
            if (items(p)%name/=0.or.spelling(v%text,v%lo,v%hi,items(p)%code)=='abstract') return
        end if
        target=s
    end function

    integer function assignment_interface(self,scope) result(opening)
        class(local_names), intent(in) :: self
        integer, intent(in) :: scope
        integer :: p
        opening=0
        p=scope
        do
            if (allocated(self%wildcard)) then
                if (self%wildcard(p)/=0) opening=-1
            end if
            if (allocated(self%assignments)) then
                if (self%assignments(p)/=0) opening=merge(self%assignments(p),-1,opening==0)
            end if
            if (p==0.or.opening<0) exit
            if (allocated(self%host)) then
                if (self%host(p)/=0) exit
            end if
            p=self%parent(p)
        end do
    end function

    subroutine specifics(self,v,items,opening,kind,candidates)
            class(local_names), intent(in) :: self
            type(semantic_source), intent(in) :: v
            type(statement), intent(in) :: items(0:)
            integer, intent(in) :: opening,kind
            integer, allocatable, intent(out) :: candidates(:)
            type(header_spec) :: h
            integer :: i,k,n,q,idx,scope
            integer, allocatable :: ids(:)
            scope=items(opening)%scope
            if (items(opening)%closing<=opening) return
            allocate(ids(8))
            n=0
            do i=opening+1,items(opening)%closing-1
                if (items(i)%scope/=opening) cycle
                if (items(i)%kind==kind) then
                    call append(ids,n,i)
                else if (items(i)%kind==stmt_procedure) then
                    call read_header(v,items,i,h)
                    if (.not.h%complete.or.h%rule/=1506) return
                    do k=h%arguments%first,h%arguments%last,2
                        q=self%head(modulo(ieor(v%hash(k),scope),size(self%head)))
                        do while(q/=0)
                            associate(r=>self%entries(q)%ref)
                                idx=r%statement
                                if (r%scope==scope.and.items(idx)%kind==kind.and.r%name==items(idx)%name) then
                                    if (same_name(v%text,v%lo,v%hi,v%hash,k,r%name)) exit
                                end if
                            end associate
                            q=self%entries(q)%next
                        end do
                        if (q==0) return
                        call append(ids,n,idx)
                    end do
                end if
            end do
            if (n>0) candidates=ids(:n)
    contains
        subroutine append(ids,n,id)
            integer, allocatable, intent(inout) :: ids(:)
            integer, intent(inout) :: n
            integer, intent(in) :: id
            if (n==size(ids)) ids=[ids,ids]
            n=n+1
            ids(n)=id
        end subroutine
    end subroutine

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
    integer function kind_origin(self,v,scope,key,found) result(origin)
        type(entity_ref), optional, intent(out) :: found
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
                        if (candidate==key) then
                            if (present(found)) found=ref
                            return
                        end if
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
            ! The outermost source unit can still inherit a selector
            ! from a submodule ancestor in a different project file.
            if (self%parent(p)==0) return
            p=self%parent(p)
        end do
    end function

    recursive subroutine resolve_selector(self,v,items,f,depth)
        integer, optional, intent(in) :: depth
        class(local_names), intent(in) :: self
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        type(type_fact), intent(inout) :: f
        character(63) :: key
        type(entity_ref) :: ref
        integer :: p,i,origin,t,id,opening
        type(declaration_facts) :: info
        if (.not.self%processor%active()) return
        p=-1-f%kind_owner
        key=f%kind
        t=0
        i=0
        if (present(depth)) i=depth
        do while(i<32)
            i=i+1
            origin=self%kind_origin(v,p,key,ref)
            if (ref%statement==0) then
                id=self%module_parameter(v,items,t,p,opening,key)
                f%kind_value=self%processor%parameter_value(id)
                return
            end if
            if (ref%entity<=0.or.iand(ref%attributes,is_constant)==0) return
            info=facts_for(v,items,ref,self)
            if (info%rank/=0.or.info%spec%category/=whole) return
            associate(init=>items(ref%statement)%decl%entities(ref%entity)%initialization)
                if (init%first==0) return
                if (init%last/=init%first+1) then
                    f%kind_value=self%query_value(v,items,ref%scope,read_query(v,span(init%first+1,init%last)),i)
                    return
                end if
                t=init%last
            end associate
            key=selector(v,v%lo(t),v%hi(t))
            f%kind_value=decimal_kind(key)
            if (f%kind_value>0.or.v%hash(t)==0) return
            p=ref%scope
        end do
    end subroutine

    recursive integer function query_value(self,v,items,scope,q,depth) result(value)
        class(local_names), intent(in) :: self
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: items(0:)
        type(kind_query), intent(in) :: q
        integer, intent(in) :: scope,depth
        integer :: origin
        type(entity_ref) :: ref
        type(declaration_facts) :: info
        type(type_fact) :: f
        value=0
        if (q%id==0.or.depth>32) return
        origin=self%kind_origin(v,scope,procedures(q%id)%name,ref)
        if (ref%name/=0.and.ref%entity/=explicit_intrinsic) return
        if (ref%name==0.and.allocated(self%wildcard)) then
            if (self%wildcard(-1-origin)/=0) return
        end if
        value=q%value(self%processor)
        if (procedures(q%id)%check/=kind_check.or.q%name=='') return
        origin=self%kind_origin(v,scope,q%name,ref)
        if (ref%statement<=0.or.ref%entity<=0) return
        info=facts_for(v,items,ref,self)
        if (info%spec%selector%last>info%spec%selector%first) then
            value=self%query_value(v,items,ref%scope,read_query(v,info%spec%selector),depth+1)
            return
        end if
        call f%set_specification(v,info%spec)
        if (f%kind_form==kind_explicit) then
            f%kind_owner=self%kind_origin(v,ref%scope,f%kind)
            if (f%kind_owner<0) call self%resolve_selector(v,items,f,depth+1)
        end if
        call f%resolve_kind(self%processor)
        value=f%kind_value
    end function

end module symbols
