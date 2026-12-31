! Map one selected semantic view into the linked project. Snapshot checks
! prevent a token from another view being interpreted as a local reference.
module project_reader
    use storage_layouts, only: storage_info
    use array_characteristics, only: array_info,unknown_bound
    use bound_expressions, only: bound_provider
    use integer_values, only: integer_stack,evaluation_depth
    use expressions, only: name_node,reference_node
    use intrinsic_catalog, only: intrinsic_id
    use kind_queries, only: kind_query
    use intrinsic_catalog, only: procedures, kind_check
    use project_model, only: double_kind
    use type_facts, only: kind_default, kind_double
    use flint_processor, only: processor_model, decimal_kind
    use procedure_interfaces, only: procedure_interface
    use flint_statements, only: stmt_function, stmt_type, stmt_interface, stmt_module, stmt_submodule, stmt_subroutine
    use bulk_scanner, only: lower, bucket
    use type_facts, only: type_fact, reference_binding
    use declared_types, only: is_constant, is_pointer
    use macro_records, only: snapshot_id
    use semantic_views, only: semantic_source
    use binding_maps, only: binding_map, binding_result, unbound, data_binding, procedure_binding, &
                       intrinsic_binding, ambiguous_binding, type_binding, opaque_binding
    use project_model, only: project_file, project_unit, unit_model, linked_type, visible, parameter_type
    use project_model, only: site_operand, site_designator, site_type
    use project_link, only: collect_project
    use project_resolution, only: lookup_cache, resolve, child
    implicit none
    private
    public :: project_lookup, file_bindings, linked_characteristics
    public :: name_resolution, resolution_label
    integer, parameter :: linked_budget=256
    integer, parameter, public :: name_unknown=0, name_local=1, name_project=2, name_dependency=3, &
        name_intrinsic=4, name_unavailable=5, name_unverified=6, name_ambiguous=7
    character(12), parameter :: resolution_label(0:*)=[character(12)::'unknown','local','project','dependency', &
        'intrinsic','unavailable','unverified','ambiguous']

    ! A lexical inquiry, independent of dispatch and result typing. Only
    ! materialize strings for a caller explicitly requesting provenance.
    type name_resolution
        integer :: status=name_unknown, file=0
        ! In the provider's composed view: a declarator token for data,
        ! or the opening statement for a named scope.
        integer :: token=0, opening=0
        logical :: incomplete=.false.
        character(:), allocatable :: module_name, remote_name, dependency_path
    end type

    type kind_lookup
        integer :: owner=0, slot=0
    end type

    ! Bind and Infer ask about the same designator in different passes.
    ! Keep only linked identities here: never cache tokens, inferred types,
    ! actual arguments or processor-dependent generic selections.
    type name_lookup
        type(binding_result) :: answer
        integer :: unit=0, form=0, via=0
        logical :: incomplete=.false.
        character(63) :: name=''
    end type

    ! One serial reader borrows the summaries and reuses the linker's
    ! export cache. Only the active view needs a statement-to-unit map.
    type, extends(bound_provider) :: project_lookup
        private
        class(project_file), pointer :: files(:)=>null()
        type(project_unit), allocatable :: entries(:)
        type(lookup_cache), allocatable :: cache
        integer, allocatable :: base(:),owner(:),definitions(:)
        integer, allocatable :: layout_units(:)
        type(snapshot_id) :: snapshot
        type(name_lookup), allocatable :: recent(:)
        logical, allocatable :: consumed(:)
        logical, public :: has_bound_assignments=.false.
    contains
        procedure :: scope_owner
        procedure :: exposed_import
        procedure :: index_consumers, unused_procedure
        procedure :: storage
        procedure, private :: lookup_name
        procedure, private :: lookup_unit
        procedure :: link => link_types
        procedure :: select_view
        procedure :: imported_object
        procedure :: bound_parameter
        procedure :: specification_value
        procedure :: imported_reference
        procedure :: resolve_name
        procedure :: resolve_component
        procedure :: local_object
        procedure :: object_origin
        procedure :: module_scope
        procedure :: provider
        procedure :: function_result
        procedure :: specific_result
        procedure :: specific_procedure
        procedure :: assignment_interface
        procedure :: assignment_specifics
        procedure :: bound_assignments
        procedure :: signature
        procedure :: same_parameter
        procedure :: resolve_selector
        procedure :: query_value
        procedure :: local_query
        procedure :: dummy_definition
        procedure :: guard_definition
        procedure :: allows_intrinsic
        procedure :: imported_intrinsic
        procedure :: declared_definition
        procedure :: component
        procedure :: type_name
    end type
contains
    subroutine link_types(self,files,external,ok)
        class(project_lookup), intent(out) :: self
        class(project_file), target, intent(in) :: files(:)
        type(unit_model), target, intent(out) :: external
        logical, intent(out) :: ok
        integer :: i,n
        call collect_project(files, external, self%entries, ok, bindings_only=.true., saved_cache=self%cache)
        if (.not. ok) return
        self%files=>files
        n=0
        do i=2,size(self%entries)
            associate(d=>self%entries(i)%unit)
                if (allocated(d%layout)) n=n+1
                if (d%kind/=stmt_type.or..not.allocated(d%types)) cycle
                if (allocated(d%types%assignments)) self%has_bound_assignments=.true.
            end associate
        end do
        if (n>0) then
            allocate(self%layout_units(n))
            n=0
            do i=2,size(self%entries)
                if (.not.allocated(self%entries(i)%unit%layout)) cycle
                n=n+1
                self%layout_units(n)=i
            end do
        end if
        allocate(self%base(size(files)+1))
        n = 1
        do i=1,size(files)
            self%base(i) = n
            if (files(i)%complete) n = n + ubound(files(i)%units, 1)
        end do
        self%base(size(files)+1) = n
    end subroutine

    subroutine select_view(self,file,view,ok)
        class(project_lookup), intent(inout) :: self
        integer, intent(in) :: file
        type(semantic_source), intent(in) :: view
        logical, intent(out) :: ok
        integer :: i,first,last,j,s,site
        ok = .false.
        if (allocated(self%owner)) deallocate(self%owner, self%definitions)
        if (.not. allocated(view%stmt)) return
        if (.not. allocated(self%base)) return
        if (file < 1 .or. file >= size(self%base)) return
        if (.not. self%entries(1)%unit%snapshots(file)%matches(view%snapshot)) return
        first = self%base(file) + 1
        last = self%base(file+1)
        allocate(self%owner(0:size(view%stmt)+last-first+1), source=0)
        ! A declaration has one type site even when its declarators have
        ! different ranks. Index only this view's declarations, once.
        allocate(self%definitions(size(view%stmt)-1), source=0)
        do i=first,last
            self%owner(self%entries(i)%unit%opening) = i
            if (.not. allocated(self%entries(i)%bindings)) cycle
            associate(d => self%entries(i)%unit)
                if (.not. allocated(d%types)) cycle
                do j=1,d%objects%n
                    site = d%types%objects(j)%site
                    s = d%facts(j)%declaration
                    if (site == 0 .or. s == 0) cycle
                    associate(answer => self%entries(i)%bindings(site))
                        select case(answer%kind)
                        case (type_binding)
                            self%definitions(s) = answer%owner
                        case (ambiguous_binding,opaque_binding)
                            self%definitions(s) = -1
                        end select
                    end associate
                end do
            end associate
        end do
        self%snapshot = view%snapshot
        ok = .true.
    end subroutine

    ! Object owners and selected specifics identify the defining unit
    ! even when USE association passes through several other modules.
    subroutine provider(self,binding,file,dependency_path,offset)
        class(project_lookup), intent(in) :: self
        type(reference_binding), intent(in) :: binding
        integer, intent(out) :: file
        character(:), allocatable, optional, intent(out) :: dependency_path
        integer, optional, intent(out) :: offset
        integer :: unit
        file=0
        if (present(offset)) offset=-1
        unit=max(binding%project_function,binding%project_subroutine)
        if (unit==0) unit=binding%object_owner
        if (unit<=1.or..not.associated(self%files)) return
        if (unit>size(self%entries)) return
        file=self%entries(unit)%file
        if (present(offset)) offset=self%entries(unit)%unit%offset
        if (file==0.or..not.present(dependency_path)) return
        if (allocated(self%files(file)%dependency_path)) dependency_path=self%files(file)%dependency_path
    end subroutine

    ! Translate a view-local scope into a linked unit. Zero means the
    ! reader has no matching view or the scope has no project entry.
    integer function scope_owner(self, view, scope) result(owner)
        class(project_lookup), intent(in) :: self
        type(semantic_source), intent(in) :: view
        integer, intent(in) :: scope

        owner = 0
        if (.not. allocated(self%owner)) return
        if (.not. self%snapshot%matches(view%snapshot)) return
        if (scope < 0 .or. scope > ubound(self%owner, 1)) return
        owner = self%owner(scope)
    end function scope_owner

    subroutine index_consumers(self)
        class(project_lookup), intent(inout) :: self
        integer :: i,j,f
        if (allocated(self%consumed)) return
        allocate(self%consumed(size(self%entries)),source=.false.)
        do i=2,size(self%entries)
            f=self%entries(i)%file
            if (.not.allocated(self%files(f)%references)) then
                ! Incomplete coverage cannot establish absence.
                self%consumed=.true.
                return
            end if
            associate(refs=>self%files(f)%references(self%entries(i)%local),imports=>self%entries(i)%unit%imports)
                do j=1,refs%n
                    call mark(i,refs%list(j)%value)
                end do
                ! An explicit USE is an API dependency even without a call.
                do j=1,imports%n
                    call mark(i,imports%list(j)%local)
                end do
            end associate
        end do
    contains
        subroutine mark(scope,key)
            integer, intent(in) :: scope
            character(*), intent(in) :: key
            type(binding_result) :: answer
            logical :: incomplete
            answer=self%lookup_unit(scope,key,site_operand,incomplete)
            if (answer%kind/=procedure_binding.or.answer%owner<=1) return
            if (answer%owner/=scope) self%consumed(answer%owner)=.true.
        end subroutine
    end subroutine

    logical function unused_procedure(self,view,opening) result(unused)
        class(project_lookup), intent(in) :: self
        type(semantic_source), intent(in) :: view
        integer, intent(in) :: opening
        integer :: id,parent
        unused=.false.
        if (.not.allocated(self%consumed)) return
        id=self%scope_owner(view,opening)
        if (id<=1) return
        if (self%consumed(id)) return
        associate(d=>self%entries(id)%unit)
            if (d%body.or..not.any(d%kind==[stmt_function,stmt_subroutine])) return
        end associate
        parent=self%entries(id)%parent
        if (parent<=1) return
        if (self%entries(parent)%unit%kind/=stmt_module) return
        unused=visible(self%entries(parent)%unit,self%entries(id)%key)
    end function

    ! Public module names may be re-exported. Even private imports can
    ! be host-associated into a separately compiled descendant.
    logical function exposed_import(self,view,scope,name) result(exposed)
        class(project_lookup), intent(in) :: self
        type(semantic_source), intent(in) :: view
        integer, intent(in) :: scope
        character(*), intent(in) :: name
        integer :: owner
        exposed=.true.
        owner=self%scope_owner(view,scope)
        if (owner<=1) return
        if (self%entries(owner)%unit%kind==stmt_module) then
            if (visible(self%entries(owner)%unit,lower(name))) return
        end if
        exposed=self%entries(owner)%has_submodules
    end function

    function storage(self,v,scope,t) result(info)
        class(project_lookup), intent(in) :: self
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: scope,t
        type(storage_info) :: info
        integer :: owner,slot,i,j
        owner=self%scope_owner(v,scope)
        if (owner<=1.or..not.allocated(self%layout_units)) return
        if (.not.allocated(self%entries(owner)%unit%layout)) return
        associate(layout=>self%entries(owner)%unit%layout)
            slot=layout%locate(t)
            info=layout%describe(slot)
            if (.not.info%common) return
            do i=1,size(self%layout_units)
                j=self%layout_units(i)
                if (j==owner) cycle
                call layout%compare(slot,self%entries(j)%unit%layout,info)
            end do
        end associate
    end function

    ! Typed inquiries need identity and visibility, not call graph labels.
    ! Treat a missing view as incomplete so it cannot authorize a fallback.
    function lookup_name(self, view, scope, name, form, incomplete, import_scope) result(answer)
        class(project_lookup), intent(inout) :: self
        type(semantic_source), intent(in) :: view
        integer, intent(in) :: scope, form
        character(*), intent(in) :: name
        logical, intent(out) :: incomplete
        integer, optional, intent(out) :: import_scope
        type(binding_result) :: answer
        integer :: idx

        incomplete = .true.
        if (present(import_scope)) import_scope = 0
        idx = self%scope_owner(view, scope)
        if (idx == 0) return
        answer=self%lookup_unit(idx,name,form,incomplete,import_scope)
    end function lookup_name

    ! The cache key uses the linked scope, never a view's statement
    ! number. Both caller references and provider selectors use it.
    function lookup_unit(self,idx,name,form,incomplete,import_scope) result(answer)
        class(project_lookup), intent(inout) :: self
        integer, intent(in) :: idx,form
        character(*), intent(in) :: name
        logical, intent(out) :: incomplete
        integer, optional, intent(out) :: import_scope
        type(binding_result) :: answer
        character(:), allocatable :: source,symbol
        integer :: h,via
        if (len_trim(name)>63) then
            answer = resolve(self%entries, self%cache, idx, name, form, source, symbol, import_scope, incomplete)
            return
        end if
        if (.not.allocated(self%recent)) allocate(self%recent(256))
        h=1+modulo(ieor(idx,bucket(name,size(self%recent))-1)+31*form,size(self%recent))
        associate(item=>self%recent(h))
            if (item%unit==idx.and.item%form==form.and.item%name==name) then
                answer=item%answer
                incomplete=item%incomplete
                if (present(import_scope)) import_scope=item%via
                return
            end if
            answer=resolve(self%entries,self%cache,idx,name,form,source,symbol,via,incomplete)
            item=name_lookup(answer,idx,form,via,incomplete,name)
            if (present(import_scope)) import_scope=via
        end associate
    end function lookup_unit

    function resolve_name(self,v,scope,name) result(info)
        class(project_lookup), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: scope
        character(*), intent(in) :: name
        type(name_resolution) :: info
        type(binding_result) :: answer
        integer :: current,via,provider_file
        current=self%scope_owner(v,scope)
        if (current<=1) then
            info%incomplete=.true.
            return
        end if
        answer=self%lookup_unit(current,lower(trim(name)),site_operand,info%incomplete,via)
        select case(answer%kind)
        case(unbound)
            return
        case(ambiguous_binding)
            info%status=name_ambiguous
        case(opaque_binding)
            info%status=name_unverified
            if (answer%owner<=1) return
            associate(item=>self%entries(answer%owner)%unit%imports%list(answer%entity))
                info%status=name_unavailable
                info%module_name=item%module_name
                info%remote_name=item%remote
            end associate
        case(intrinsic_binding)
            info%status=name_intrinsic
        case default
            if (answer%owner<=1) then
                if (answer%kind==data_binding.and.answer%entity>0) info%status=name_intrinsic
                return
            end if
            info%file=self%entries(answer%owner)%file
            if (info%file<=0) return
            if (answer%kind==data_binding) then
                call self%object_origin(answer%owner,answer%entity,provider_file,info%token)
            else if (answer%kind==procedure_binding.or.answer%kind==type_binding) then
                info%opening=self%entries(answer%owner)%unit%opening
            end if
            if (allocated(self%files(info%file)%dependency_path)) then
                info%status=name_dependency
                info%dependency_path=self%files(info%file)%dependency_path
            else if (via/=0.or.info%file/=self%entries(current)%file) then
                info%status=name_project
            else
                info%status=name_local
            end if
        end select
    end function

    ! Follow a simple chain of declared objects, never a same-spelled
    ! component in an unrelated type. Calls and subscripts need inference.
    function resolve_component(self,v,scope,first,last) result(info)
        class(project_lookup), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: scope,first,last
        type(name_resolution) :: info
        type(binding_result) :: answer
        type(linked_type) :: receiver,member
        integer :: owner,slot,t,via
        logical :: found
        character(:), allocatable :: name
        owner=self%scope_owner(v,scope)
        if (owner<=1.or.first<1.or.last>size(v%lo).or.last<=first.or.mod(last-first,2)/=0) return
        name=lower(transfer(v%text(v%lo(first)+1:v%hi(first)),repeat(' ',v%hi(first)-v%lo(first))))
        answer=self%lookup_unit(owner,name,site_operand,info%incomplete,via)
        if (answer%kind/=data_binding.or.answer%owner<=1.or.answer%entity<=0) return
        receiver=self%entries(answer%owner)%type_of(answer%entity)
        do t=first+2,last,2
            if (v%hi(t-1)-v%lo(t-1)/=1.or.v%text(v%lo(t-1)+1)/='%') return
            owner=receiver%definition
            call self%component(v,scope,owner,t,member,found,slot)
            if (.not.found) return
            receiver=member
        end do
        call self%object_origin(owner,slot,info%file,info%token)
        if (info%file>0) info%status=merge(name_local,name_project,info%file==self%entries(self%owner(scope))%file)
    end function

    ! Only classify a visible import when its declaration settles the
    ! parentheses. Generic dispatch and component lookup still need Infer.
    integer function imported_reference(self,v,scope,t) result(kind)
        class(project_lookup), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: scope,t
        character(v%hi(t)-v%lo(t)) :: name
        type(binding_result) :: answer
        logical :: incomplete
        integer :: via
        kind=unbound
        name=transfer(v%text(v%lo(t)+1:v%hi(t)),name)
        answer=self%lookup_name(v,scope,lower(name),site_operand,incomplete,via)
        if (incomplete) return
        if (via==0) then
            if (answer%owner<=1.or.answer%kind/=data_binding) return
            if (.not.self%entries(answer%owner)%unit%module_interface) return
        end if
        select case(answer%kind)
        case(data_binding)
            if (answer%owner>1) then
                associate(d=>self%entries(answer%owner)%unit)
                    if (.not.allocated(d%types)) return
                    if (d%types%objects(answer%entity)%rank>0) kind=data_binding
                end associate
            else if (answer%owner==0) then
                associate(info=>parameter_type(answer%entity))
                    if (info%rank>0) kind=data_binding
                end associate
            end if
        case(procedure_binding)
            if (answer%owner<=1) return
            associate(e=>self%entries(answer%owner))
                if (e%unit%kind==stmt_function.and..not.e%unit%abstract.and.e%parent>1) kind=procedure_binding
            end associate
        case(intrinsic_binding)
            if (answer%entity>0) kind=intrinsic_binding
        end select
    end function

    ! Keep the local definition (and its original component spellings)
    ! only if it agrees with the linked declaration. An opaque or ambiguous
    ! import must not fall through to a like-named host type.
    subroutine declared_definition(self,v,statement,local,definition)
        class(project_lookup), intent(in) :: self
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: statement
        integer, intent(inout) :: local
        integer, intent(out) :: definition
        definition = 0
        if (.not. allocated(self%definitions)) return
        if (.not. self%snapshot%matches(v%snapshot)) return
        if (statement < 1 .or. statement > size(self%definitions)) return
        if (self%definitions(statement) == 0) return
        if (self%owner(local) /= self%definitions(statement)) local = 0
        definition = max(0, self%definitions(statement))
    end subroutine

    logical function module_scope(self,owner) result(found)
        class(project_lookup), intent(in) :: self
        integer, intent(in) :: owner
        found=.false.
        if (.not.allocated(self%entries)) return
        if (owner<=1.or.owner>size(self%entries)) return
        associate(k=>self%entries(owner)%unit%kind)
            found=k==stmt_module.or.k==stmt_submodule
        end associate
    end function

    ! Join a local declarator to the same slot a USE client would see.
    ! Check the statement too: a spelling match alone is insufficient.
    subroutine local_object(self,v,scope,s,t,owner,slot)
        class(project_lookup), intent(in) :: self
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: scope,s,t
        integer, intent(out) :: owner,slot
        character(v%hi(t)-v%lo(t)) :: key
        integer :: idx,j
        owner = 0
        slot = 0
        idx = self%scope_owner(v, scope)
        if (idx == 0) return
        associate(d => self%entries(idx)%unit)
            key = lower(transfer(v%text(v%lo(t)+1:v%hi(t)), key))
            j = d%objects%locate(key)
            if (j == 0) return
            if (d%facts(j)%declaration /= s .or. d%facts(j)%indirect) return
            owner = idx
            slot = j
        end associate
    end subroutine

    ! Semantic token in the defining file's selected view, including
    ! declarators sharing a statement. Never use a client's alias spelling.
    subroutine object_origin(self,owner,slot,file,token)
        class(project_lookup), intent(in) :: self
        integer, intent(in) :: owner,slot
        integer, intent(out) :: file,token
        file = 0
        token = 0
        if (.not. allocated(self%entries)) return
        if (owner <= 1 .or. owner > size(self%entries)) return
        associate(e => self%entries(owner))
            if (slot < 1 .or. slot > e%unit%objects%n) return
            if (.not. allocated(e%unit%types)) return
            if (.not. allocated(e%unit%types%objects)) return
            token = e%unit%types%objects(slot)%name_token
            if (token > 0) file = e%file
        end associate
    end subroutine

    ! Search only the receiver's declared type. A private component is
    ! accessible from its defining scope and descendants (including BLOCK).
    subroutine component(self,v,scope,definition,t,info,found,object_slot)
        class(project_lookup), intent(in) :: self
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: scope,definition,t
        type(linked_type), intent(out) :: info
        logical, intent(out) :: found
        integer, optional, intent(out) :: object_slot
        character(v%hi(t)-v%lo(t)) :: key
        integer :: slot,p
        found = .false.
        if (.not. allocated(self%owner)) return
        if (.not. self%snapshot%matches(v%snapshot)) return
        if (definition <= 1 .or. definition > size(self%entries)) return
        associate(e => self%entries(definition))
            if (e%unit%kind /= stmt_type) return
            key = lower(transfer(v%text(v%lo(t)+1:v%hi(t)), key))
            slot = e%unit%objects%locate(key)
            if (slot == 0) return
            if (e%unit%facts(slot)%indirect) return
            if (.not. visible(e%unit, key)) then
                p = self%owner(scope)
                do while(p > 1 .and. p /= e%parent)
                    p = self%entries(p)%parent
                end do
                if (p <= 1) return
            end if
            info = e%type_of(slot)
            if (present(object_slot)) object_slot = slot
            found = .true.
        end associate
    end subroutine

    integer function specification_value(self,v,scope,t,values) result(x)
        class(project_lookup), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: scope,t,values(:)
        type(procedure_interface), pointer :: sig
        integer :: target,parent
        x=unknown_bound
        target=self%specific_procedure(v,scope,t,stmt_function)
        if (target<=1) return
        parent=self%entries(target)%parent
        if (parent<=1) return
        if (self%entries(parent)%unit%kind/=stmt_module.and.self%entries(parent)%unit%kind/=stmt_submodule) return
        if (self%scope_owner(v,scope)==target) return
        sig=>self%signature(target)
        if (associated(sig)) x=sig%integer_result(values)
    end function

    subroutine bound_parameter(self,v,scope,t,result)
        class(project_lookup), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: scope,t
        type(array_info), intent(out) :: result
        type(binding_result) :: answer
        integer :: via,budget
        logical :: incomplete
        character(v%hi(t)-v%lo(t)) :: name
        name=transfer(v%text(v%lo(t)+1:v%hi(t)),name)
        answer=self%lookup_name(v,scope,lower(name),site_operand,incomplete,via)
        if (incomplete.or.via==0.or.answer%kind/=data_binding.or.answer%owner<=1.or.answer%entity<=0) return
        associate(d=>self%entries(answer%owner)%unit)
            if (.not.allocated(d%types)) return
            associate(obj=>d%types%objects(answer%entity))
                if (iand(obj%attributes,is_constant)==0.or..not.allocated(obj%bounds)) return
                budget=linked_budget
                call linked_bounds(self,answer%owner,answer%entity,result,budget,0)
            end associate
        end associate
    end subroutine

    ! Resolve in the declaring unit, including its USE renames and host
    ! associations. The owned summary stays reusable under a different link.
    recursive subroutine linked_bounds(self,owner,slot,result,budget,depth)
        class(project_lookup), intent(inout) :: self
        integer, intent(in) :: owner,slot,depth
        type(array_info), intent(out) :: result
        integer, intent(inout) :: budget
        type(array_info) :: remote
        type(kind_lookup) :: item
        type(binding_result) :: answer
        type(integer_stack) :: stack
        integer :: i,j,k,axis,value,id,upper(15),count,vector_size
        logical :: incomplete
        if (depth>evaluation_depth.or.budget<=0.or.owner<=1.or.slot<=0) return
        associate(obj=>self%entries(owner)%unit%types%objects(slot))
            if (.not.allocated(obj%bounds)) return
            result=obj%bounds
            if (.not.allocated(obj%pending)) return
            upper=unknown_bound
            count=0
            vector_size=-1
            expressions: do i=1,size(obj%pending%list)
                axis=obj%pending%list(i)%axis
                call stack%reset()
                associate(terms=>obj%pending%list(i)%terms)
                    do j=1,size(terms)
                        budget=budget-1
                        if (budget<0) return
                        associate(term=>terms(j))
                            value=term%value
                            id=0
                            select case(term%op)
                            case(name_node)
                                item=parameter_at(self,owner,trim(term%name))
                                if (item%owner<=1) cycle expressions
                                call linked_bounds(self,item%owner,item%slot,remote,budget,depth+1)
                                if (remote%rank==1.and.abs(axis)==1.and.size(terms)==1.and.obj%pending%single) then
                                    k=remote%extent(1)
                                    if (k<1.or.k>15) cycle expressions
                                    if (vector_size>=0.and.vector_size/=k) then
                                        result%rank=-1
                                        result%constraint=832
                                        return
                                    end if
                                    if (vector_size<0.and.result%rank==1) result%lower(:k)=result%lower(1)
                                    vector_size=k
                                    result%rank=k
                                    if (remote%count==k) then
                                        if (axis<0) then
                                            result%lower(:k)=remote%value(:k)
                                        else
                                            upper(:k)=remote%value(:k)
                                        end if
                                    end if
                                    cycle expressions
                                end if
                                if (remote%rank/=0.or.remote%count/=0) cycle expressions
                                value=remote%value(1)
                            case(reference_node)
                                answer=self%lookup_unit(owner,trim(term%name),site_designator,incomplete)
                                if (incomplete.or.(answer%kind/=unbound.and.answer%kind/=intrinsic_binding)) cycle expressions
                                id=intrinsic_id(term%name)
                            end select
                            if (.not.stack%apply(term%op,value,id)) cycle expressions
                        end associate
                    end do
                end associate
                value=stack%result()
                if (value==unknown_bound) cycle
                if (axis==0) then
                    result%value(1)=value
                else if (axis<0) then
                    result%lower(-axis)=value
                    if (obj%pending%single) result%lower=value
                else if (axis<=15) then
                    upper(axis)=value
                    if (obj%pending%single) upper=value
                else
                    result%value(axis-15)=value
                    count=count+1
                end if
            end do expressions
            if (count>0.and.count==result%extent(1)) result%count=count
            do i=1,min(result%rank,15)
                if (result%lower(i)==unknown_bound.or.upper(i)==unknown_bound) cycle
                result%extent(i)=max(0,upper(i)-result%lower(i)+1)
            end do
        end associate
    end subroutine

    subroutine imported_object(self,v,scope,t,opening,owner,info,slot)
        class(project_lookup), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: scope,t
        integer, intent(out) :: opening,owner
        integer, intent(out) :: slot
        type(linked_type), intent(out) :: info
        type(binding_result) :: answer
        character(v%hi(t)-v%lo(t)) :: name
        integer :: via,current,budget
        logical :: incomplete,by_use
        opening = 0
        owner = 0
        slot = 0
        name = transfer(v%text(v%lo(t)+1:v%hi(t)), name)
        answer = self%lookup_name(v, scope, lower(name), site_operand, incomplete, via)
        by_use=via/=0
        current=self%scope_owner(v,scope)
        if (current<=1) return
        ! Host association can cross a submodule boundary without USE.
        ! A provider's statement numbers are not in the selected view.
        if (via==0) then
            if (incomplete.or.answer%kind/=data_binding.or.answer%owner<=1) return
            via=answer%owner
            if (self%entries(via)%file==self%entries(current)%file) then
                ! Even in one file an interface body is outside the
                ! implementation's lexical host chain.
                if (.not.self%entries(via)%unit%module_interface.or.via==current) return
                via=current
            end if
        end if
        if (self%entries(via)%file/=self%entries(current)%file) then
            via=current
            do while(self%entries(via)%parent>1)
                if (self%entries(self%entries(via)%parent)%file/=self%entries(via)%file) exit
                via=self%entries(via)%parent
            end do
        end if
        opening = self%entries(via)%unit%opening
        if (answer%kind /= data_binding) return
        if (answer%owner == 0) then
            if (incomplete) return
            slot = answer%entity
            info = parameter_type(slot)
            return
        end if
        owner = answer%owner
        slot = answer%entity
        info = self%entries(owner)%type_of(answer%entity)
        if (allocated(self%entries(owner)%unit%types)) then
            if (allocated(self%entries(owner)%unit%types%objects(slot)%pending)) then
                budget=linked_budget
                call linked_bounds(self,owner,slot,info%bounds,budget,0)
                info%rank=info%bounds%rank
            end if
        end if
        info%use_associated=by_use
    end subroutine

    integer function guard_definition(self,v,scope,name) result(definition)
        class(project_lookup), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: scope
        character(*), intent(in) :: name
        type(binding_result) :: answer
        logical :: incomplete
        definition=0
        answer=self%lookup_name(v,scope,name,site_type,incomplete)
        if (.not.incomplete.and.answer%kind==type_binding) definition=answer%owner
    end function

    ! Reuse the declaration site already resolved in this link. Provider
    ! tokens and statement numbers are never read in the caller's view.
    integer function dummy_definition(self,provider,name) result(definition)
        class(project_lookup), intent(in) :: self
        integer, intent(in) :: provider
        character(*), intent(in) :: name
        integer :: slot
        type(linked_type) :: info
        definition=0
        associate(e=>self%entries(provider))
            slot=e%unit%objects%locate(trim(name))
            if (slot==0) return
            ! GNU Fortran 10-12 can free an invalid selector when the
            ! function result is used directly as an ASSOCIATE selector.
            info=e%type_of(slot)
            definition=info%definition
        end associate
    end function

    ! A dummy's selector belongs to the provider. An actual's selector
    ! originates in a local scope (negative) or a linked unit (positive).
    ! Equal spellings alone cannot establish identity across these views.
    logical function same_parameter(self,v,provider,key,actual) result(equal)
        class(project_lookup), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: provider
        character(*), intent(in) :: key
        type(type_fact), intent(in) :: actual
        integer :: origin
        type(kind_lookup) :: expected,observed
        equal=.false.
        origin=actual%kind_owner
        if (origin<0) origin=self%scope_owner(v,-1-origin)
        if (origin<=1.or.provider<=1) return
        expected=parameter_at(self,provider,trim(key))
        if (expected%slot==0) return
        observed=parameter_at(self,origin,trim(actual%kind))
        equal=expected%owner==observed%owner.and.expected%slot==observed%slot
    end function

    ! Follow only scalar integer PARAMETER aliases. Keep resolution
    ! independent of the selected profile so one link can serve many.
    subroutine resolve_selector(self,v,model,f,provider)
        class(project_lookup), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        type(processor_model), intent(in) :: model
        type(type_fact), intent(inout) :: f
        integer, optional, intent(in) :: provider
        integer :: scope
        scope=f%kind_owner
        if (scope<0) scope=self%scope_owner(v,-1-scope)
        if (present(provider)) scope=provider
        if (scope<=1.or..not.model%active()) return
        f%kind_value=selector_value(self,model,scope,f%kind,0)
    end subroutine

    recursive integer function selector_value(self,model,owner,name,depth) result(value)
        class(project_lookup), intent(inout) :: self
        type(processor_model), intent(in) :: model
        integer, intent(in) :: owner,depth
        character(*), intent(in) :: name
        integer :: scope,i,k
        character(63) :: key
        type(kind_lookup) :: item
        value=0
        if (len_trim(name)>len(key)) return
        scope=owner
        key=name
        do i=depth+1,32
            value=decimal_kind(key)
            if (value>0) return
            item=parameter_at(self,scope,trim(key))
            if (item%slot==0) return
            if (item%owner==0) then
                value=model%parameter_value(item%slot)
                return
            end if
            scope=item%owner
            associate(types=>self%entries(scope)%unit%types)
                k=types%objects(item%slot)%initializer
                if (k==0) return
                if (k<double_kind) then
                    value=self%query_value(model,scope,types%queries(double_kind-k),i)
                    return
                end if
                if (len(types%selectors%list(k)%value)>len(key)) return
                key=lower(types%selectors%list(k)%value)
            end associate
        end do
    end function

    integer function local_query(self,v,model,scope,q) result(value)
        class(project_lookup), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        type(processor_model), intent(in) :: model
        integer, intent(in) :: scope
        type(kind_query), intent(in) :: q
        integer :: owner
        owner=self%scope_owner(v,scope)
        value=self%query_value(model,owner,q,0)
    end function

    ! Project only owned evidence. Provider token indices cannot be
    ! interpreted in a consumer view. Processor-dependent queries follow.
    function linked_characteristics(info,owner) result(f)
        type(linked_type), intent(in) :: info
        integer, intent(in) :: owner
        type(type_fact) :: f
        f%category=info%category
        f%storage_bytes=info%storage_bytes
        f%char_length=info%char_length
        call f%set_bounds(info%rank,info%bounds)
        f%project_definition=info%definition
        if (info%default_kind) call f%set_kind(kind_default)
        if (info%double_precision) call f%set_kind(kind_double)
        if (.not.allocated(info%selector)) return
        if (len(info%selector)==0.or.len(info%selector)>len(f%kind).or.index(info%selector,' ')/=0) return
        call f%set_selector(lower(info%selector),merge(owner,0,index('0123456789',info%selector(:1))==0))
    end function

    recursive integer function query_value(self,model,scope,q,depth) result(value)
        class(project_lookup), intent(inout) :: self
        type(processor_model), intent(in) :: model
        integer, intent(in) :: scope,depth
        type(kind_query), intent(in) :: q
        type(binding_result) :: answer
        logical :: incomplete
        type(linked_type) :: info
        type(type_fact) :: f
        integer :: owner
        value=0
        if (q%id==0.or.scope<=1.or.depth>32) return
        answer=self%lookup_unit(scope,trim(procedures(q%id)%name),site_designator,incomplete)
        if (incomplete.or.(answer%kind/=intrinsic_binding.and.answer%kind/=unbound)) return
        value=q%value(model)
        if (procedures(q%id)%check/=kind_check.or.q%name=='') return
        answer=self%lookup_unit(scope,trim(q%name),site_operand,incomplete)
        if (incomplete.or.answer%kind/=data_binding.or.answer%entity<=0) return
        owner=answer%owner
        if (owner==0) then
            info=parameter_type(answer%entity)
        else
            info=self%entries(owner)%type_of(answer%entity)
        end if
        if (info%query%id/=0) then
            value=self%query_value(model,owner,info%query,depth+1)
        else if (allocated(info%selector)) then
            value=selector_value(self,model,owner,lower(info%selector),depth)
        else
            f=linked_characteristics(info,owner)
            call f%resolve_kind(model)
            value=f%kind_value
        end if
    end function

    function parameter_at(self,scope,name) result(item)
        class(project_lookup), intent(inout) :: self
        integer, intent(in) :: scope
        character(*), intent(in) :: name
        type(kind_lookup) :: item
        type(binding_result) :: answer
        logical :: incomplete
        answer=self%lookup_unit(scope,name,site_operand,incomplete)
        if (incomplete.or.answer%kind/=data_binding.or.answer%entity<=0) return
        if (answer%owner/=0) then
            associate(d=>self%entries(answer%owner)%unit)
                if (.not.allocated(d%types)) return
                if (iand(d%types%objects(answer%entity)%attributes,is_constant)==0) return
            end associate
        end if
        item=kind_lookup(answer%owner,answer%entity)
    end function

    ! Resolve only a visible specific. An explicit result object belongs
    ! to the provider, and its slot never identifies the procedure itself.
    integer function specific_procedure(self,v,scope,t,kind,candidates) result(target)
        class(project_lookup), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: scope,t
        integer, intent(in) :: kind
        integer, allocatable, optional, intent(out) :: candidates(:)
        integer :: i,j
        type(binding_result) :: answer
        character(v%hi(t)-v%lo(t)) :: name
        logical :: incomplete
        target = 0
        name = transfer(v%text(v%lo(t)+1:v%hi(t)), name)
        ! Lexical lookup: a global spelling alone is not a binding.
        answer = self%lookup_name(v, scope, lower(name), site_operand, incomplete)
        if (incomplete .or. answer%kind /= procedure_binding .or. answer%owner <= 1) return
        associate(e => self%entries(answer%owner))
            if (e%unit%kind==stmt_interface.and.present(candidates)) then
                if (.not.allocated(e%specifics)) return
                do i=1,size(e%specifics)
                    j=e%specifics(i)
                    if (j==0) return
                    if (self%entries(j)%unit%kind/=kind.or.self%entries(j)%unit%abstract) return
                end do
                candidates=e%specifics
                return
            end if
            if (e%unit%kind /= kind .or. e%unit%abstract .or. e%parent == 1) return
            target = answer%owner
        end associate
    end function

    integer function assignment_interface(self,v,scope) result(owner)
        class(project_lookup), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: scope
        type(binding_result) :: answer
        logical :: incomplete
        owner=-1
        answer=self%lookup_name(v,scope,'assignment(=)',site_operand,incomplete)
        if (incomplete) return
        if (answer%kind==unbound) owner=0
        if (answer%kind/=procedure_binding.or.answer%owner<=1) return
        if (self%entries(answer%owner)%unit%kind==stmt_interface) owner=answer%owner
    end function

    subroutine bound_assignments(self,definition,ids)
        class(project_lookup), intent(in) :: self
        integer, intent(in) :: definition
        integer, allocatable, intent(out) :: ids(:)
        integer :: j,parent
        if (definition<=1.or.definition>size(self%entries)) return
        associate(e=>self%entries(definition))
            parent=e%parent
            if (parent<=1.or..not.allocated(e%unit%types)) return
            if (.not.allocated(e%unit%types%assignments)) return
            if (e%unit%types%incomplete_assignment) then
                allocate(ids(1),source=0)
                return
            end if
            associate(a=>e%unit%types%assignments)
                allocate(ids(a%n))
                do j=1,a%n
                    ids(j)=child(self%entries,parent,a%list(j)%value,.true.)
                    if (ids(j)>1) then
                        if (self%entries(ids(j))%unit%kind/=stmt_subroutine) ids(j)=0
                    end if
                end do
            end associate
        end associate
    end subroutine

    subroutine assignment_specifics(self,owner,ids)
        class(project_lookup), intent(in) :: self
        integer, intent(in) :: owner
        integer, allocatable, intent(out) :: ids(:)
        integer :: j
        if (owner<=1.or.owner>size(self%entries)) return
        if (.not.allocated(self%entries(owner)%specifics)) return
        associate(candidates=>self%entries(owner)%specifics)
            if (size(candidates)==0.or.any(candidates<=1)) return
            do j=1,size(candidates)
                if (self%entries(candidates(j))%unit%kind/=stmt_subroutine) return
            end do
            ids=candidates
        end associate
    end subroutine

    function signature(self,target) result(sig)
        class(project_lookup), intent(in) :: self
        integer, intent(in) :: target
        type(procedure_interface), pointer :: sig
        nullify(sig)
        if (target<=1.or.target>size(self%entries)) return
        associate(unit=>self%entries(target)%unit)
            if (.not.allocated(unit%types)) return
            if (allocated(unit%types%interface)) sig=>unit%types%interface
        end associate
    end function

    subroutine function_result(self,v,scope,t,target,elemental,info)
        class(project_lookup), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: scope,t
        integer, intent(out) :: target
        logical, intent(out) :: elemental
        type(linked_type), intent(out) :: info
        target = self%specific_procedure(v,scope,t,stmt_function)
        call self%specific_result(target,elemental,info)
    end subroutine

    subroutine specific_result(self,target,elemental,info)
        class(project_lookup), intent(in) :: self
        integer, intent(in) :: target
        logical, intent(out) :: elemental
        type(linked_type), intent(out) :: info
        integer :: slot
        elemental=.false.
        if (target == 0) return
        associate(e => self%entries(target))
            if (.not. allocated(e%unit%types)) return
            elemental = e%unit%types%elemental
            slot = e%unit%types%result_slot
            if (slot == 0) return
            if (e%unit%facts(slot)%indirect) then
                if (iand(e%unit%types%objects(slot)%attributes,is_pointer)==0) return
            end if
            info = e%type_of(slot)
        end associate
    end subroutine

    integer function imported_intrinsic(self,v,scope,name) result(id)
        class(project_lookup), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: scope
        character(*), intent(in) :: name
        type(binding_result) :: answer
        logical :: incomplete
        id=0
        answer=self%lookup_name(v,scope,name,site_operand,incomplete)
        if (.not.incomplete.and.answer%kind==intrinsic_binding) id=answer%entity
    end function

    ! The caller has already matched a supported intrinsic spelling. Use
    ! the normal designator lookup to check for a shadowing project entity.
    logical function allows_intrinsic(self,v,scope,name) result(ok)
        class(project_lookup), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: scope
        character(*), intent(in) :: name
        type(binding_result) :: answer
        logical :: incomplete
        ok = .false.
        answer = self%lookup_name(v, scope, name, site_designator, incomplete)
        if (incomplete) return
        ! At a project root resolve stops before implicit intrinsic lookup.
        ok = answer%kind == intrinsic_binding .or. answer%kind == unbound
    end function

    function type_name(self,definition) result(name)
        class(project_lookup), intent(in) :: self
        integer, intent(in) :: definition
        character(:), allocatable :: name
        name = self%entries(definition)%unit%name
    end function

    ! Materialize only the current file's semantic-token lookup table.
    ! Site order within a unit is stable even for duplicate macro arguments.
    subroutine file_bindings(entries,file,view,map,ok)
        type(project_unit), intent(in) :: entries(:)
        integer, intent(in) :: file
        type(semantic_source), intent(in) :: view
        type(binding_map), intent(out) :: map
        logical, intent(out) :: ok
        integer :: i,j,t,left,right,n
        ok = .false.
        if (.not. allocated(view%stmt)) return
        if (size(entries) == 0 .or. file < 1) return
        if (.not. associated(entries(1)%unit)) return
        associate(group => entries(1)%unit)
            if (.not. allocated(group%snapshots)) return
            if (file > size(group%snapshots)) return
            if (.not. group%snapshots(file)%matches(view%snapshot)) return
        end associate
        ! collect_project stores each file's units contiguously.
        left = 2
        right = size(entries) + 1
        do while(left < right)
            i = left + (right - left) / 2
            if (entries(i)%file < file) then
                left = i + 1
            else
                right = i
            end if
        end do
        n = 0
        right = left
        do while(right <= size(entries))
            if (entries(right)%file /= file) exit
            if (allocated(entries(right)%bindings)) n = n + size(entries(right)%bindings)
            right = right + 1
        end do
        ok = .true.
        map%snapshot = view%snapshot
        map%linked = .true.
        if (n == 0) return
        allocate(map%slot(size(view%lo)), source=0)
        allocate(map%answers(n))
        n = 0
        units: do i=left,right-1
            if (.not. allocated(entries(i)%bindings)) cycle
            do j=1,size(entries(i)%bindings)
                associate(site => entries(i)%unit%sites(j))
                    t = site%token
                    if (t < 1 .or. t > size(view%lo)) exit units
                    if (view%source_lo(t) /= site%offset) exit units
                    associate(label => entries(i)%unit%spellings(site%first:site%last))
                        if (view%hi(t) - view%lo(t) /= len(label)) exit units
                        if (transfer(view%text(view%lo(t)+1:view%hi(t)), label) /= label) exit units
                    end associate
                    n = n + 1
                    map%slot(t) = n
                    map%answers(n) = entries(i)%bindings(j)
                    associate(answer => map%answers(n))
                        if (answer%owner > 0) then
                            if (entries(answer%owner)%file /= file) answer%declaration = 0
                        end if
                    end associate
                end associate
            end do
        end do units
        ok = n == size(map%answers)
        if (.not. ok) map = binding_map(answers=null())
    end subroutine
end module project_reader
