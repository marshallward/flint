! Per-file semantic summaries own their strings, independent of source
! buffers. The linked index borrows summaries and groups externals in slot 1.
module project
    use iso_fortran_env, only: error_unit
    use bulk_scanner, only: lower, bucket
    use preprocessing, only: string, macro_history, snapshot_id
    use frontend, only: source_index, index_buffer
    use expansion, only: semantic_source, expansion_workspace
    use syntax, only: statement, classify, intrinsic_name
    use declarations, only: spelling, group_end, span
    use symbols, only: declared_entity, declared_rank, type_specification, read_specification, unknown, use_head, function_header
    use symbols, only: argument_lists, binding_result, binding_map, unbound, data_binding, procedure_binding, &
                       intrinsic_binding, indirect_binding, ambiguous_binding, type_binding, opaque_binding, numeric_type
    implicit none
    private
    public :: project_file, unit_model, project_unit, summarize, collect_project, published
    public :: names, visible, sort_names, project_map, source_map, call_ref
    public :: file_bindings, linked_type, project_lookup
    ! Optional source correspondence for consumers attaching annotations.
    type source_map
        type(statement), allocatable :: st(:)
        type(span), allocatable :: args(:)
        integer, allocatable :: owner(:)
    end type
    type name_index
        integer, allocatable :: slot(:)
    end type
    type names
        type(string), allocatable :: list(:)
        type(name_index), allocatable :: index
        integer :: n=0
    contains
        procedure :: add, has, locate
    end type
    type call_site
        integer :: scope,offset,token,first,last
        character :: form   ! C: CALL, F: designator, V: operand; navigation: I import, E extends, T type, D dispatch
    end type
    type use_edge
        character(:), allocatable :: module_name
        type(names) :: excluded
        logical :: standard=.false.
    end type
    type object_info
        integer :: numeric=0,declaration=0
        logical :: scalar_type_only=.false.,indirect=.false.
    end type
    ! Optional, indexed by the same object slots as facts. Positive kind
    ! indices refer to spellings owned by the declaring unit. A type site
    ! is local to this summary; its binding belongs to one project link.
    integer, parameter :: default_kind=-1, double_kind=-2
    type object_type
        integer :: category=unknown, rank=-1, kind=0, site=0
        integer :: name_token=0
    end type
    type type_table
        type(object_type), allocatable :: objects(:)
        type(names) :: selectors
        integer :: result_slot=0
        logical :: elemental=.false.
    end type
    type linked_type
        integer :: category=unknown, rank=-1, definition=0
        character(:), allocatable :: selector
        logical :: default_kind=.false., double_precision=.false.
    end type
    type unit_model
        character(:), allocatable :: name, host
        ! The synthetic external group owns one identity per input, even
        ! for empty files and incomplete scopes with no linked units.
        type(snapshot_id), allocatable :: snapshots(:)
        integer :: result_numeric=0,offset=0
        character(16) :: kind
        integer :: parent=0,opening=0
        logical :: abstract=.false., default_public=.true., body=.false.
        type(names) :: args, exports, hidden, specifics, imports
        type(use_edge), allocatable :: uses(:)
        type(call_site), allocatable :: sites(:)
        character(:), allocatable :: spellings
        integer :: count=0
        type(names) :: objects, externals, intrinsics
        type(object_info), allocatable :: facts(:)
        type(type_table), allocatable :: types
    end type
    type project_file
        type(snapshot_id) :: snapshot
        type(unit_model), allocatable :: units(:)
        logical :: complete=.false.
    end type
    type header_map
        integer :: parent=0
        type(source_index) :: idx
        type(project_file) :: file
        type(source_map) :: map
    end type
    type, extends(source_map) :: project_map
        type(header_map), allocatable :: headers(:)
    end type
    type call_ref
        character(:), allocatable :: label, origin, remote
        integer :: target=0
        logical :: ambiguous=.false.
    end type
    type lookup_result
        character(:), allocatable :: name,via,remote
        type(binding_result) :: answer
        integer :: scope,next
        logical :: incomplete
    end type
    type import_index
        integer, allocatable :: head(:),next(:)
    end type
    type lookup_cache
        logical :: typing=.false.
        integer :: heads(0:4095)=0, count=0, cycles=0
        logical, allocatable :: visiting(:)
        type(lookup_result), allocatable :: results(:)
        type(names) :: modules
        integer, allocatable :: module_id(:)
        type(import_index), allocatable :: imports(:)
    end type
    type project_unit
        type(unit_model), pointer :: unit=>null()
        type(call_ref), allocatable :: calls(:)
        type(binding_result), allocatable :: bindings(:)
        integer, allocatable :: specifics(:)
        integer :: file=0, local=0
        character(:), allocatable :: key
        ! Root is the containing module, submodule or external group.
        ! Parent follows host association, including across module roots.
        integer :: parent=0,root=0
        integer :: first_child=0, next_sibling=0
        type(name_index), allocatable :: children
    contains
        procedure :: type_of
    end type
    ! One serial reader borrows the summaries and reuses the linker's
    ! export cache. Only the active view needs a statement-to-unit map.
    type project_lookup
        private
        type(project_unit), allocatable :: entries(:)
        type(lookup_cache), allocatable :: cache
        integer, allocatable :: base(:),owner(:),definitions(:)
        type(snapshot_id) :: snapshot
    contains
        procedure :: link => link_types
        procedure :: select_view
        procedure :: imported_object
        procedure :: local_object
        procedure :: object_origin
        procedure :: function_result
        procedure :: specific_procedure
        procedure :: allows_intrinsic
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
        call collect_project(files,external,self%entries,ok,bindings_only=.true.,saved_cache=self%cache)
        if (.not.ok) return
        allocate(self%base(size(files)+1))
        n=1
        do i=1,size(files)
            self%base(i)=n
            if (files(i)%complete) n=n+ubound(files(i)%units,1)
        end do
        self%base(size(files)+1)=n
    end subroutine

    subroutine select_view(self,file,view,ok)
        class(project_lookup), intent(inout) :: self
        integer, intent(in) :: file
        type(semantic_source), intent(in) :: view
        logical, intent(out) :: ok
        integer :: i,first,last,j,s,site
        ok=.false.
        if (allocated(self%owner)) deallocate(self%owner,self%definitions)
        if (.not.allocated(self%base)) return
        if (file<1.or.file>=size(self%base)) return
        if (.not.self%entries(1)%unit%snapshots(file)%matches(view%snapshot)) return
        first=self%base(file)+1
        last=self%base(file+1)
        allocate(self%owner(0:size(view%stmt)+last-first+1),source=0)
        ! A declaration has one type site even when its declarators have
        ! different ranks. Index only this view's declarations, once.
        allocate(self%definitions(size(view%stmt)-1),source=0)
        do i=first,last
            self%owner(self%entries(i)%unit%opening)=i
            if (.not.allocated(self%entries(i)%bindings)) cycle
            associate(d=>self%entries(i)%unit)
                if (.not.allocated(d%types)) cycle
                do j=1,d%objects%n
                    site=d%types%objects(j)%site
                    s=d%facts(j)%declaration
                    if (site==0.or.s==0) cycle
                    associate(answer=>self%entries(i)%bindings(site))
                        select case(answer%kind)
                        case (type_binding)
                            self%definitions(s)=answer%owner
                        case (ambiguous_binding,opaque_binding)
                            self%definitions(s)=-1
                        end select
                    end associate
                end do
            end associate
        end do
        self%snapshot=view%snapshot
        ok=.true.
    end subroutine

    ! Keep the local definition (and its original component spellings)
    ! only if it agrees with the linked declaration. An opaque or ambiguous
    ! import must not fall through to a like-named host type.
    subroutine declared_definition(self,v,statement,local,definition)
        class(project_lookup), intent(in) :: self
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: statement
        integer, intent(inout) :: local
        integer, intent(out) :: definition
        definition=0
        if (.not.allocated(self%definitions)) return
        if (.not.self%snapshot%matches(v%snapshot)) return
        if (statement<1.or.statement>size(self%definitions)) return
        if (self%definitions(statement)==0) return
        if (self%owner(local)/=self%definitions(statement)) local=0
        definition=max(0,self%definitions(statement))
    end subroutine

    ! Join a local declarator to the same slot a USE client would see.
    ! Check the statement too: a spelling match alone is insufficient.
    subroutine local_object(self,v,scope,s,t,owner,slot)
        class(project_lookup), intent(in) :: self
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: scope,s,t
        integer, intent(out) :: owner,slot
        character(v%hi(t)-v%lo(t)) :: key
        integer :: idx,j
        owner=0
        slot=0
        if (.not.allocated(self%owner)) return
        if (.not.self%snapshot%matches(v%snapshot)) return
        idx=self%owner(scope)
        if (idx==0) return
        associate(d=>self%entries(idx)%unit)
            key=lower(transfer(v%text(v%lo(t)+1:v%hi(t)),key))
            j=d%objects%locate(key)
            if (j==0) return
            if (d%facts(j)%declaration/=s.or.d%facts(j)%indirect) return
            owner=idx
            slot=j
        end associate
    end subroutine

    ! Semantic token in the defining file's selected view, including
    ! declarators sharing a statement. Never use a client's alias spelling.
    subroutine object_origin(self,owner,slot,file,token)
        class(project_lookup), intent(in) :: self
        integer, intent(in) :: owner,slot
        integer, intent(out) :: file,token
        file=0
        token=0
        if (.not.allocated(self%entries)) return
        if (owner<=1.or.owner>size(self%entries)) return
        associate(e=>self%entries(owner))
            if (slot<1.or.slot>e%unit%objects%n) return
            if (.not.allocated(e%unit%types)) return
            if (.not.allocated(e%unit%types%objects)) return
            token=e%unit%types%objects(slot)%name_token
            if (token>0) file=e%file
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
        found=.false.
        if (.not.allocated(self%owner)) return
        if (.not.self%snapshot%matches(v%snapshot)) return
        if (definition<=1.or.definition>size(self%entries)) return
        associate(e=>self%entries(definition))
            if (e%unit%kind/='type') return
            key=lower(transfer(v%text(v%lo(t)+1:v%hi(t)),key))
            slot=e%unit%objects%locate(key)
            if (slot==0) return
            if (e%unit%facts(slot)%indirect) return
            if (.not.visible(e%unit,key)) then
                p=self%owner(scope)
                do while(p>1.and.p/=e%parent)
                    p=self%entries(p)%parent
                end do
                if (p<=1) return
            end if
            info=e%type_of(slot)
            if (present(object_slot)) object_slot=slot
            found=.true.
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
        character(:), allocatable :: source,symbol
        character(v%hi(t)-v%lo(t)) :: name
        integer :: idx,via
        opening=0
        owner=0
        slot=0
        if (.not.allocated(self%owner)) return
        if (.not.self%snapshot%matches(v%snapshot)) return
        idx=self%owner(scope)
        if (idx==0) return
        name=transfer(v%text(v%lo(t)+1:v%hi(t)),name)
        answer=resolve(self%entries,self%cache,idx,lower(name),source,symbol,import_scope=via)
        if (via==0) return
        opening=self%entries(via)%unit%opening
        if (answer%kind/=data_binding) return
        owner=answer%owner
        slot=answer%entity
        info=self%entries(owner)%type_of(answer%entity)
    end subroutine

    ! Resolve only a visible specific. An explicit result object belongs
    ! to the provider, and its slot never identifies the procedure itself.
    integer function specific_procedure(self,v,scope,t,kind) result(target)
        class(project_lookup), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: scope,t
        character(*), intent(in) :: kind
        type(binding_result) :: answer
        character(:), allocatable :: source,symbol
        character(v%hi(t)-v%lo(t)) :: name
        integer :: idx
        logical :: incomplete
        target=0
        if (.not.allocated(self%owner)) return
        if (.not.self%snapshot%matches(v%snapshot)) return
        idx=self%owner(scope)
        if (idx==0) return
        name=transfer(v%text(v%lo(t)+1:v%hi(t)),name)
        ! Omit CALLED: a global spelling alone is not a binding.
        answer=resolve(self%entries,self%cache,idx,lower(name),source,symbol,incomplete=incomplete)
        if (incomplete.or.answer%kind/=procedure_binding.or.answer%owner<=1) return
        associate(e=>self%entries(answer%owner))
            if (e%unit%kind/=kind.or.e%unit%abstract.or.e%parent==1) return
            target=answer%owner
        end associate
    end function

    subroutine function_result(self,v,scope,t,target,elemental,info)
        class(project_lookup), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: scope,t
        integer, intent(out) :: target
        logical, intent(out) :: elemental
        type(linked_type), intent(out) :: info
        integer :: slot
        elemental=.false.
        target=self%specific_procedure(v,scope,t,'function')
        if (target==0) return
        associate(e=>self%entries(target))
            if (.not.allocated(e%unit%types)) return
            elemental=e%unit%types%elemental
            slot=e%unit%types%result_slot
            if (slot==0) return
            if (e%unit%facts(slot)%indirect) return
            info=e%type_of(slot)
        end associate
    end subroutine

    ! The caller has already matched a supported intrinsic spelling. Use
    ! the normal designator lookup to check for a shadowing project entity.
    logical function allows_intrinsic(self,v,scope,name) result(ok)
        class(project_lookup), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: scope
        character(*), intent(in) :: name
        type(binding_result) :: answer
        character(:), allocatable :: source,symbol
        integer :: idx
        logical :: incomplete
        ok=.false.
        if (.not.allocated(self%owner)) return
        if (.not.self%snapshot%matches(v%snapshot)) return
        idx=self%owner(scope)
        if (idx==0) return
        answer=resolve(self%entries,self%cache,idx,name,source,symbol,.false.,incomplete=incomplete)
        if (incomplete) return
        ! At a project root resolve stops before implicit intrinsic lookup.
        ok=answer%kind==intrinsic_binding.or.answer%kind==unbound
    end function

    function type_name(self,definition) result(name)
        class(project_lookup), intent(in) :: self
        integer, intent(in) :: definition
        character(:), allocatable :: name
        name=self%entries(definition)%unit%name
    end function

    ! Query the declaring unit, including for a renamed import. Never
    ! interpret a declaration statement number in the caller's view.
    function type_of(self,slot) result(info)
        class(project_unit), intent(in) :: self
        integer, intent(in) :: slot
        type(linked_type) :: info
        if (.not.associated(self%unit)) return
        if (.not.allocated(self%unit%types)) return
        if (slot<1.or.slot>self%unit%objects%n) return
        associate(t=>self%unit%types%objects(slot))
            info%category=t%category
            info%rank=t%rank
            info%default_kind=t%kind==default_kind
            info%double_precision=t%kind==double_kind
            if (t%kind>0) info%selector=self%unit%types%selectors%list(t%kind)%value
            if (t%site==0.or..not.allocated(self%bindings)) return
            associate(answer=>self%bindings(t%site))
                if (answer%kind==type_binding) info%definition=answer%owner
            end associate
        end associate
    end function

    logical function has(self,name)
        class(names), intent(in) :: self
        character(*), intent(in) :: name
        has=self%locate(name)/=0
    end function

    ! Keep stable insertion order and exact Fortran string equality.
    ! Tiny sets (most USE lists and argument lists) need no extra allocation.
    integer function locate(self,name) result(idx)
        class(names), intent(in) :: self
        character(*), intent(in) :: name
        integer :: i
        if (allocated(self%index)) then
            associate(slots=>self%index%slot)
                i=bucket(name,size(slots))
                do
                    idx=slots(i)
                    if (idx==0) return
                    if (self%list(idx)%value==name) return
                    i=mod(i,size(slots))+1
                end do
            end associate
        end if
        do i=1,self%n
            if (self%list(i)%value == name) then
                idx=i
                return
            end if
        end do
        idx=0
    end function

    subroutine index_name(items,j)
        class(names), intent(inout) :: items
        integer, intent(in) :: j
        integer :: i
        associate(slots=>items%index%slot)
            i=bucket(items%list(j)%value,size(slots))
            do while(slots(i)/=0)
                i=mod(i,size(slots))+1
            end do
            slots(i)=j
        end associate
    end subroutine

    subroutine reindex(items)
        class(names), intent(inout) :: items
        integer :: i
        if (allocated(items%index)) deallocate(items%index)
        if (items%n<16) return
        allocate(items%index)
        allocate(items%index%slot(2*size(items%list)+1),source=0)
        do i=1,items%n
            call index_name(items,i)
        end do
    end subroutine

    subroutine add(self,name,position)
        class(names), intent(inout) :: self
        character(*), intent(in) :: name
        integer, optional, intent(out) :: position
        type(string), allocatable :: more(:)
        integer :: i
        i=self%locate(name)
        if (present(position)) position=i
        if (i/=0) return
        if (.not.allocated(self%list)) allocate(self%list(4))
        if (size(self%list)==self%n) then
            allocate(more(2*self%n))
            do i=1,self%n
                call move_alloc(self%list(i)%value,more(i)%value)
            end do
            call move_alloc(more,self%list)
            call reindex(self)
        end if
        self%n=self%n+1
        self%list(self%n)%value=name
        if (present(position)) position=self%n
        if (allocated(self%index)) call index_name(self,self%n)
    end subroutine

    subroutine sort_names(items)
        type(names), intent(inout) :: items
        integer :: i,j
        character(:), allocatable :: tmp
        do i=2,items%n
            call move_alloc(items%list(i)%value,tmp)
            j=i
            do while(j>1)
                if (items%list(j-1)%value<=tmp) exit
                call move_alloc(items%list(j-1)%value,items%list(j)%value)
                j=j-1
            end do
            call move_alloc(tmp,items%list(j)%value)
        end do
        if (allocated(items%index)) call reindex(items)
    end subroutine

    logical function visible(unit,key)
        type(unit_model), intent(in) :: unit
        character(*), intent(in) :: key
        visible=unit%exports%has(key).or.(unit%default_public.and..not.unit%hidden%has(key))
    end function

    subroutine summarize(view,file,ok,map,history,operands,navigation,types,declarations_only)
        type(semantic_source), intent(in) :: view
        class(project_file), intent(out) :: file
        logical, intent(out) :: ok
        type(project_map), optional, intent(out) :: map
        type(macro_history), optional, intent(in) :: history
        logical, optional, intent(in) :: operands
        logical, optional, intent(in) :: navigation,types,declarations_only
        type(project_map) :: work
        type(expansion_workspace) :: scratch
        type(header_map) :: temporary
        integer :: i,s,p,n

        n=0
        if (present(history)) n=history%included
        ! Typed sites must all refer to the same snapshot. Use
        ! compose_includes before requesting types for included sources.
        ok=.false.
        if (present(types)) then
            if (types.and.n>0) return
        end if
        call summarize_source(view,file,ok,work%source_map,.true.,operands,navigation,types,declarations_only)
        if (.not.ok) return
        if (present(map)) allocate(work%headers(n))
        s=1
        do i=1,n
            associate(h=>history%includes(i),st=>work%st)
                ! Insertion offsets are nondecreasing, including nested
                ! headers. The next statement (even END) identifies the owner.
                do while(s<size(view%stmt))
                    if (view%stmt(s)/=view%stmt(s+1)) then
                        if (view%source_lo(view%stmt(s)+1)>=h%offset) exit
                    end if
                    s=s+1
                end do
                if (s>=size(view%stmt)) exit
                p=work%owner(st(s)%scope)
                if (p==0) cycle
            end associate
            ! Only annotation clients retain header views. For binding
            ! summaries release each index as soon as its facts are merged.
            if (present(map)) then
                call summarize_header(work%headers(i))
            else
                call summarize_header(temporary)
            end if
            if (.not.ok) return
        end do
        if (present(map)) then
            call move_alloc(work%headers,map%headers)
            call move_alloc(work%st,map%st)
            call move_alloc(work%args,map%args)
            call move_alloc(work%owner,map%owner)
        end if
        file%complete=.true.
    contains
        subroutine summarize_header(part)
            type(header_map), intent(out) :: part
            integer :: j
            associate(h=>history%includes(i))
                call index_buffer(h%path,h%text,part%idx,ok,standard=.false.,physical_units=.false., &
                                  mask=h%mask,macros=history,timeline=h%timeline,workspace=scratch, &
                                  fixed=history%fixed,fixed_length=history%fixed_length)
            end associate
            if (.not.ok.or.part%idx%statements==0) return
            call summarize_source(part%idx%view,part%file,ok,part%map,.false.)
            if (.not.ok) return
            part%parent=p
            associate(d=>file%units(p),included=>part%file%units(0))
                do j=1,included%objects%n
                    call add_object(d,included%objects%list(j)%value,included%facts(j))
                end do
                call merge_names(d%externals,included%externals)
                call merge_names(d%intrinsics,included%intrinsics)
                call merge_names(d%exports,included%exports)
                call merge_names(d%hidden,included%hidden)
            end associate
        end subroutine

        subroutine merge_names(dest,src)
            type(names), intent(inout) :: dest
            type(names), intent(in) :: src
            integer :: j
            do j=1,src%n
                call dest%add(src%list(j)%value)
            end do
        end subroutine
    end subroutine

    subroutine add_object(d,key,facts,info)
        type(unit_model), intent(inout) :: d
        character(*), intent(in) :: key
        type(object_info), intent(in) :: facts
        type(object_type), optional, intent(in) :: info
        type(object_info), allocatable :: larger(:)
        type(object_type), allocatable :: more(:)
        integer :: slot,prior
        logical :: shaped,dimension_only
        prior=d%objects%n
        call d%objects%add(key,slot)
        if (.not.allocated(d%facts)) allocate(d%facts(4))
        if (slot>size(d%facts)) then
            allocate(larger(2*size(d%facts)))
            larger(:size(d%facts))=d%facts
            call move_alloc(larger,d%facts)
        end if
        ! DIMENSION can precede the type declaration.
        shaped=slot<=prior.and..not.d%facts(slot)%scalar_type_only
        dimension_only=slot<=prior.and.d%facts(slot)%declaration==0
        d%facts(slot)=facts
        if (shaped) d%facts(slot)%scalar_type_only=.false.
        if (allocated(d%types)) then
            if (.not.allocated(d%types%objects)) then
                allocate(d%types%objects(size(d%facts)))
            else if (size(d%types%objects)<slot) then
                allocate(more(size(d%facts)))
                more(:prior)=d%types%objects
                call move_alloc(more,d%types%objects)
            end if
            if (present(info)) d%types%objects(slot)=info
            ! Separate DIMENSION bounds aren't collected yet. Avoid
            ! reporting a scalar when the shape appeared first.
            if (dimension_only) d%types%objects(slot)%rank=-1
        end if
    end subroutine

    subroutine summarize_source(view,file,ok,map,main_file,operands,navigation,types,declarations_only)
        logical, intent(in) :: main_file
        logical, optional, intent(in) :: operands,navigation,types,declarations_only
        type(semantic_source), target, intent(in) :: view
        class(project_file), intent(inout) :: file
        logical, intent(out) :: ok
        type(source_map), intent(out) :: map
        type(statement), allocatable :: st(:)
        type(span), allocatable :: args(:)
        integer, allocatable :: owner(:),wildcards(:)
        character, contiguous, pointer :: text(:)
        integer, contiguous, pointer :: lo(:),hi(:),hash(:),stmt(:)
        integer :: n,s,p,a,b,j,k,last,implicit_mains,binding_part
        character(:), allocatable :: word,key
        logical :: unrestricted,standard_module,include_operands,relations,typed,executable

        ok=.false.
        file%snapshot=view%snapshot
        include_operands=.false.
        relations=.false.
        typed=.false.
        if (present(types)) typed=types
        executable=.true.
        if (present(declarations_only)) executable=.not.declarations_only
        if (present(navigation)) relations=navigation
        if (present(operands)) include_operands=operands
        text=>view%text
        lo=>view%lo
        hi=>view%hi
        hash=>view%hash
        stmt=>view%stmt
        call classify(text,lo,hi,hash,stmt,view%units,st)
        call argument_lists(text,lo,hi,stmt,st,args)
        allocate(owner(0:ubound(st,1)),source=0)
        n=0
        if (main_file) then
            do s=size(stmt),ubound(st,1)
                n=n+1
                owner(s)=n
            end do
        end if
        implicit_mains=n
        do s=1,size(stmt)-1
            if (st(s)%name>0.or.st(s)%kind=='interface'.or.st(s)%kind=='block') then
                if (st(s)%closing==0) return
                n=n+1
                owner(s)=n
            end if
        end do
        allocate(file%units(0:n))
        ! Size each scope's unrestricted imports once. Appending with an
        ! array constructor repeatedly deep-copies nested exclusion lists.
        allocate(wildcards(0:n),source=0)
        do s=1,size(stmt)-1
            if (st(s)%kind/='use') cycle
            call use_head(view,st(s)%code,stmt(s+1),j,k,unrestricted)
            if (.not.unrestricted) cycle
            p=owner(st(s)%scope)
            wildcards(p)=wildcards(p)+1
        end do
        do p=0,n
            if (wildcards(p)>0) allocate(file%units(p)%uses(wildcards(p)))
        end do
        wildcards=0
        do j=1,implicit_mains
            file%units(j)%opening=size(stmt)+j-1
            file%units(j)%name='(unnamed)'
            file%units(j)%kind='program'
            file%units(j)%offset=view%source_lo(st(size(stmt)+j-1)%code)
        end do
        file%units(0)%name='External'
        file%units(0)%kind='external'
        binding_part=-1
        do s=1,size(stmt)-1
            p=owner(st(s)%scope)
            last=stmt(s+1)
            a=st(s)%code
            if (a>last) cycle
            if (owner(s)>0) then
                associate(d=>file%units(owner(s)))
                    d%opening=s
                    d%parent=p
                    d%offset=view%source_lo(a)
                    d%kind=st(s)%kind
                    d%name=''
                    b=st(s)%name
                    if (b>0) d%name=token(b)
                    if (d%kind=='function') then
                        ! Only explicit intrinsic type prefixes. Do not
                        ! infer a result from a name inside a selector.
                        do j=a,b-2
                            word=spelling(text,lo,hi,j)
                            if (word=='(') exit
                            d%result_numeric=numeric_type(word)
                            if (d%result_numeric/=0) exit
                        end do
                    end if
                    if (d%kind=='submodule') then
                        d%host=lower(token(a+2))
                        d%name=token(a+2)//'@'//d%name
                        if (last==a+6) d%host=d%host//'@'//lower(token(a+4))
                    end if
                    d%abstract=spelling(text,lo,hi,a)=='abstract'
                    if (d%kind=='type') then
                        do j=a+1,b-1
                            if (token(j-1)/=',') cycle
                            select case(spelling(text,lo,hi,j))
                            case ('abstract')
                                d%abstract=.true.
                            case ('public')
                                call file%units(p)%exports%add(lower(d%name))
                            case ('private')
                                call file%units(p)%hidden%add(lower(d%name))
                            case ('extends')
                                if (.not.relations.or.j+3>=b.or.p==0) cycle
                                if (token(j+1)=='('.and.hash(j+2)/=0.and.token(j+3)==')') &
                                    call add_site(d,j+2,'E')
                            end select
                        end do
                    end if
                    if (d%kind=='interface'.and.b>0) then
                        do j=b+1,last
                            d%name=d%name//token(j)
                        end do
                    end if
                    if (file%units(p)%kind=='interface') then
                        d%body=.true.
                        d%abstract=file%units(p)%abstract
                        call file%units(p)%specifics%add(lower(d%name))
                        d%parent=file%units(p)%parent
                    end if
                    if (args(s)%first>0) then
                        do j=args(s)%first,args(s)%last
                            if (hash(j)/=0) call d%args%add(lower(token(j)))
                        end do
                    end if
                end associate
                cycle
            end if
            associate(d=>file%units(p))
                select case(st(s)%kind)
                case ('contains')
                    if (d%kind=='type') binding_part=p
                case ('public','private')
                    ! PRIVATE after CONTAINS governs type-bound procedures.
                    if (p==binding_part) cycle
                    if (a==last) d%default_public=st(s)%kind=='public'
                    do j=a+1,last
                        if (hash(j)==0) cycle
                        if (st(s)%kind=='public') then
                            call d%exports%add(lower(token(j)))
                        else
                            call d%hidden%add(lower(token(j)))
                        end if
                    end do
                case ('use')
                    call use_head(view,a,last,j,k,unrestricted,standard_module)
                    if (j==0) cycle
                    key=lower(token(j))
                    if (unrestricted) then
                        wildcards(p)=wildcards(p)+1
                        d%uses(wildcards(p))%module_name=key
                        d%uses(wildcards(p))%standard=standard_module
                    end if
                    do while(k<=last)
                        if (hash(k)/=0) then
                            word=lower(token(k))
                            if (relations) call add_site(d,k,'I')
                            if (k+2<=last) then
                                if (token(k+1)=='=>') k=k+2
                            end if
                            call d%imports%add(word//':'//key//':'//lower(token(k)))
                            if (unrestricted) call d%uses(wildcards(p))%excluded%add(lower(token(k)))
                        end if
                        k=k+1
                    end do
                case ('declaration')
                    call declare(d)
                    if (include_operands) then
                        do k=1,size(st(s)%decl%entities)
                            associate(init=>st(s)%decl%entities(k)%initialization)
                                if (init%first==0) cycle
                                if (count(text(lo(init%first+1:init%last)+1)=='+')<2) cycle
                                call collect_sites(init%first+1,init%last)
                            end associate
                        end do
                    end if
                case ('procedure','generic','final')
                    if (d%kind/='interface') cycle
                    j=a+1
                    do k=j,last
                        if (token(k)=='::'.or.spelling(text,lo,hi,k)=='procedure') j=k+1
                    end do
                    do k=j,last
                        if (hash(k)==0) cycle
                        if (k>j) then
                            if (token(k-1)/=',') cycle
                        end if
                        call d%specifics%add(lower(token(k)))
                    end do
                case default
                    if (st(s)%tag=='X') then
                        select case(st(s)%kind)
                        case ('external','intrinsic')
                            do j=a+1,last
                                if (hash(j)==0) cycle
                                if (st(s)%kind=='external') then
                                    call d%externals%add(lower(token(j)))
                                else
                                    call d%intrinsics%add(lower(token(j)))
                                end if
                            end do
                        case ('dimension')
                            if (typed.and..not.allocated(d%types)) allocate(d%types)
                            j=a+1
                            do while(j<last)
                                if (hash(j)/=0.and.token(j+1)=='(') then
                                    key=lower(token(j))
                                    k=d%objects%locate(key)
                                    if (k==0) then
                                        call add_object(d,key,object_info())
                                    else
                                        d%facts(k)%scalar_type_only=.false.
                                        if (typed) d%types%objects(k)%rank=-1
                                    end if
                                    j=group_end(text,lo,hi,j+1,last)
                                    if (j==0) exit
                                end if
                                j=j+1
                            end do
                        end select
                    end if
                    if (.not.executable.or.index('EeC',st(s)%tag)==0.or.st(s)%kind=='format') cycle
                    call collect_sites(a+1,last)
                end select
            end associate
        end do
        ! Resolve RESULT after collecting all declarators. Prefix types
        ! use the same object slots, selector pool and linked type sites.
        if (typed) then
            do p=1,n
                associate(d=>file%units(p))
                    if (d%kind/='function') cycle
                    s=d%opening
                    call record_result(d)
                end associate
            end do
        end if
        call move_alloc(st,map%st)
        call move_alloc(args,map%args)
        call move_alloc(owner,map%owner)
        ok=.true.
    contains
        function token(idx) result(value)
            integer, intent(in) :: idx
            character(hi(idx)-lo(idx)) :: value
            value=transfer(text(lo(idx)+1:hi(idx)),value)
        end function

        subroutine record_result(d)
            type(unit_model), intent(inout) :: d
            type(type_specification) :: spec
            type(object_type) :: info
            integer :: t,slot
            logical :: elemental
            call function_header(view,st(s),s,t,spec,elemental)
            if (t==0) return
            if (.not.allocated(d%types)) allocate(d%types)
            d%types%elemental=elemental
            key=lower(token(t))
            slot=d%objects%locate(key)
            if (spec%category/=unknown) then
                call store_spec(d,spec,info)
                info%rank=0
                if (slot>0) info%rank=-1 ! Standalone DIMENSION.
                call add_object(d,key,object_info(declaration=s),info)
                slot=d%objects%locate(key)
            end if
            d%types%result_slot=slot
        end subroutine

        subroutine store_spec(d,spec,info)
            type(unit_model), intent(inout) :: d
            type(type_specification), intent(in) :: spec
            type(object_type), intent(out) :: info
            integer :: t
            if (spec%type_name/=0) then
                call add_site(d,spec%type_name,'T')
                info%site=d%count
            end if
            if (.not.typed) return
            if (.not.allocated(d%types)) allocate(d%types)
            info%category=spec%category
            if (spec%default_kind) info%kind=default_kind
            if (spec%double_precision) info%kind=double_kind
            t=spec%selector%first
            if (t>0) call store_selector(d%types%selectors,t,spec%selector%last,info%kind)
        end subroutine

        subroutine declare(d)
            type(unit_model), intent(inout) :: d
            integer :: h
            character(16) :: access,attr
            logical :: external,intrinsic
            type(object_info) :: facts
            type(object_type) :: info
            type(type_specification) :: spec
            access=''
            external=.false.
            intrinsic=.false.
            associate(decl=>st(s)%decl)
                if (typed.or.relations) then
                    spec=read_specification(view,decl%spec%first,decl%spec%last)
                    call store_spec(d,spec,info)
                end if
                facts%numeric=numeric_type(spelling(text,lo,hi,decl%spec%first))
                if (main_file) facts%declaration=s
                facts%indirect=decl%is_procedure
                do h=1,size(decl%attributes)
                    attr=spelling(text,lo,hi,decl%attributes(h)%first)
                    if (attr=='public'.or.attr=='private') access=attr
                    if (attr=='external') external=.true.
                    if (attr=='intrinsic') intrinsic=.true.
                end do
                do h=1,size(decl%entities)
                    if (typed.and.main_file) info%name_token=decl%entities(h)%tokens%first
                    if (typed) info%rank=declared_rank(view,st,declared_entity(st,s,h))
                    key=lower(token(decl%entities(h)%tokens%first))
                    if (access=='public') call d%exports%add(key)
                    if (access=='private') call d%hidden%add(key)
                    if (external) then
                        call d%externals%add(key)
                        call add_object(d,key,facts,info)
                    else if (intrinsic) then
                        call d%intrinsics%add(key)
                    else
                        facts%scalar_type_only=size(decl%attributes)==0.and..not.decl%is_procedure.and. &
                            decl%entities(h)%tokens%first==decl%entities(h)%tokens%last
                        call add_object(d,key,facts,info)
                    end if
                end do
            end associate
        end subroutine

        ! Preserve token boundaries even when expansion packed spellings
        ! together. This is a symbolic expression, never a target kind value.
        ! Keep both bytes and length local. Passing an allocatable
        ! character function directly to add can give concurrent calls
        ! a shared hidden result length with GNU Fortran 16.
        subroutine store_selector(pool,first,finish,slot)
            type(names), intent(inout) :: pool
            integer, intent(in) :: first,finish
            integer, intent(out) :: slot
            character(:), allocatable :: value
            integer :: i,pos,width
            allocate(character(sum(hi(first:finish)-lo(first:finish))+finish-first) :: value)
            pos=1
            do i=first,finish
                if (i>first) then
                    value(pos:pos)=' '
                    pos=pos+1
                end if
                width=hi(i)-lo(i)
                value(pos:pos+width-1)=token(i)
                pos=pos+width
            end do
            call pool%add(value,slot)
        end subroutine

        subroutine collect_sites(left,right)
            integer, intent(in) :: left,right
            integer :: caller
            caller=p
            do while(file%units(caller)%kind=='block')
                caller=file%units(caller)%parent
            end do
            call candidates(file%units(caller),left,right)
        end subroutine

        subroutine candidates(d,left,right)
            type(unit_model), intent(inout) :: d
            integer, intent(in) :: left,right
            integer :: t,action
            logical :: terms,operand
            terms=.false.
            if (include_operands) terms=count(text(lo(left:right)+1)=='+')>=2
            action=0
            if (st(s)%kind=='call') action=a
            if (st(s)%action>0) then
                if (spelling(text,lo,hi,st(s)%action)=='call') action=st(s)%action
            end if
            word=spelling(text,lo,hi,a)
            if (relations.and.action>0) then
                t=action+1
                do while(t+2<=right)
                    if (token(t+1)/='%') exit
                    t=t+2
                end do
                if (t>action+1) call add_site(d,t,'D')
            end if
            do t=left,right
                if (hash(t)==0) cycle
                operand=t/=action+1
                if (t<right) then
                    ! In CALL obj%method(...) the receiver is not the callee.
                    if (t==action+1.and.token(t+1)/='(') cycle
                    operand=operand.and.token(t+1)/='('
                end if
                if (operand.and..not.terms) cycle
                if (text(lo(t-1)+1)=='%') cycle
                key=lower(token(t))
                if (keyword_group(t,key,word)) cycle
                call add_site(d,t,merge('V',merge('C','F',t==action+1),operand))
            end do
        end subroutine

        ! Preserve case and repeated occurrences without a heap
        ! allocation (and deep copy during growth) for every name.
        subroutine add_site(d,t,form)
            type(unit_model), intent(inout) :: d
            integer, intent(in) :: t
            character, intent(in) :: form
            type(call_site), allocatable :: more(:)
            character(:), allocatable :: larger
            integer :: used,n
            if (.not.allocated(d%sites)) then
                allocate(d%sites(8))
                allocate(character(64) :: d%spellings)
            end if
            if (size(d%sites)==d%count) then
                allocate(more(2*d%count))
                more(:d%count)=d%sites
                call move_alloc(more,d%sites)
            end if
            used=0
            if (d%count>0) used=d%sites(d%count)%last
            n=used+hi(t)-lo(t)
            if (n>len(d%spellings)) then
                allocate(character(max(n,2*len(d%spellings))) :: larger)
                larger(:used)=d%spellings(:used)
                call move_alloc(larger,d%spellings)
            end if
            d%spellings(used+1:n)=token(t)
            d%count=d%count+1
            d%sites(d%count)=call_site(p,view%source_lo(t),t,used+1,n,form)
        end subroutine

        logical function keyword_group(t,name,initial) result(keyword)
            integer, intent(in) :: t
            character(*), intent(in) :: name,initial
            integer :: h,action
            keyword=.false.
            select case(name)
            case ('if')
                keyword=initial=='else'.and.t==a+1
            case ('case','type','rank')
                keyword=initial=='select'.and.t==a+1
            case ('is')
                keyword=(initial=='type'.or.initial=='class').and.t==a+1
            case ('while','concurrent')
                if (initial/='do') return
                do h=a+1,t-1
                    if (verify(token(h),'0123456789,')/=0) return
                end do
                keyword=.true.
            case default
                action=a
                if (st(s)%action>0) action=st(s)%action
                if (t==action) then
                    select case(name)
                    case ('read','write','open','close','inquire','backspace','rewind','endfile','flush','wait','allocate')
                        keyword=.true.
                    end select
                else if (t==action+2.and.spelling(text,lo,hi,action)=='allocate') then
                    h=group_end(text,lo,hi,t+1,last)
                    if (h>0.and.h<last) keyword=token(h+1)=='::'
                end if
            end select
        end function
    end subroutine

    subroutine collect_project(files,external,entries,ok,bindings_only,saved_cache)
        class(project_file), target, intent(in) :: files(:)
        type(unit_model), target, intent(out) :: external
        type(project_unit), allocatable, intent(out) :: entries(:)
        type(lookup_cache), optional, allocatable, intent(out) :: saved_cache
        logical, intent(out) :: ok
        logical, optional, intent(in) :: bindings_only
        logical :: edges
        integer :: f,i,j,k,n,base,slot
        integer, allocatable :: counts(:)
        type(lookup_cache), allocatable :: cache
        allocate(cache)
        cache%typing=present(saved_cache)
        edges=.true.
        if (present(bindings_only)) edges=.not.bindings_only
        ok=.false.
        external%name='External'
        external%kind='external'
        external%snapshots=files%snapshot
        n=1
        do f=1,size(files)
            if (.not.files(f)%complete) then
                if (edges) return
                cycle
            end if
            n=n+ubound(files(f)%units,1)
        end do
        allocate(entries(n),cache%module_id(n))
        entries(1)%unit=>external
        entries(1)%key='External'
        n=1
        do f=1,size(files)
            if (.not.files(f)%complete) cycle
            base=n
            do i=1,ubound(files(f)%units,1)
                n=n+1
                entries(n)%unit=>files(f)%units(i)
                associate(e=>entries(n),d=>files(f)%units(i))
                    e%file=f
                    e%local=i
                    e%key=lower(d%name)
                    if (d%kind=='block') then
                        e%parent=base+d%parent
                        ! Make BLOCK-local types searchable for typed
                        ! queries. Documentation excludes BLOCK subtrees.
                        if (cache%typing) e%root=entries(e%parent)%root
                        cycle
                    end if
                    if (d%kind=='module'.or.d%kind=='submodule') then
                        j=cache%modules%n
                        call cache%modules%add(e%key,slot)
                        if (slot<=j) then
                            if (edges) then
                                write(error_unit,'(a)') 'Duplicate module: '//d%name
                                return
                            end if
                            ! Ambiguous provider, not a failure of unrelated scopes.
                            cache%module_id(slot)=0
                        else
                            cache%module_id(slot)=n
                        end if
                        e%root=n
                        cycle
                    end if
                    if (d%abstract.and.d%kind/='type') cycle
                    if (d%kind=='interface'.and.(len(d%name)==0.or.d%specifics%n==0)) cycle
                    e%parent=base+d%parent
                    if (d%parent==0) then
                        e%parent=1
                        entries(1)%root=1
                    end if
                    e%root=entries(e%parent)%root
                end associate
            end do
        end do
        ! A submodule can precede its host in traversal order.
        do i=2,n
            if (.not.allocated(entries(i)%unit%host)) cycle
            slot=cache%modules%locate(entries(i)%unit%host)
            if (slot==0) cycle
            j=cache%module_id(slot)
            k=j
            do while(k>1)
                if (k==i) then
                    if (edges) then
                        write(error_unit,'(a)') 'Cyclic submodule ancestry: '//entries(i)%key
                        return
                    end if
                    j=0
                    exit
                end if
                k=entries(k)%parent
            end do
            entries(i)%parent=j
        end do
        ! Small scopes use one chain. Large scopes keep source order
        ! within each bucket, including generic/specific overloads.
        allocate(counts(n),source=0)
        do i=2,n
            j=entries(i)%parent
            if (j==0.or.entries(i)%root==0.or.entries(i)%root==i) cycle
            counts(j)=counts(j)+1
        end do
        do j=1,n
            if (counts(j)<16) cycle
            allocate(entries(j)%children)
            allocate(entries(j)%children%slot(2*counts(j)+1),source=0)
        end do
        do i=n,2,-1
            j=entries(i)%parent
            if (j==0.or.entries(i)%root==0.or.entries(i)%root==i) cycle
            if (allocated(entries(j)%children)) then
                associate(head=>entries(j)%children%slot)
                    k=bucket(entries(i)%key,size(head))
                    entries(i)%next_sibling=head(k)
                    head(k)=i
                end associate
            else
                entries(i)%next_sibling=entries(j)%first_child
                entries(j)%first_child=i
            end if
        end do
        call link_calls(entries,edges,cache)
        if (present(saved_cache)) call move_alloc(cache,saved_cache)
        ok=.true.
    end subroutine

    ! Materialize only the current file's semantic-token lookup table.
    ! Site order within a unit is stable even for duplicate macro arguments.
    subroutine file_bindings(entries,file,view,map,ok)
        type(project_unit), intent(in) :: entries(:)
        integer, intent(in) :: file
        type(semantic_source), intent(in) :: view
        type(binding_map), intent(out) :: map
        logical, intent(out) :: ok
        integer :: i,j,t,left,right,n
        ok=.false.
        if (.not.allocated(view%stmt)) return
        if (size(entries)==0.or.file<1) return
        if (.not.associated(entries(1)%unit)) return
        associate(group=>entries(1)%unit)
            if (.not.allocated(group%snapshots)) return
            if (file>size(group%snapshots)) return
            if (.not.group%snapshots(file)%matches(view%snapshot)) return
        end associate
        ! collect_project stores each file's units contiguously.
        left=2
        right=size(entries)+1
        do while(left<right)
            i=left+(right-left)/2
            if (entries(i)%file<file) then
                left=i+1
            else
                right=i
            end if
        end do
        n=0
        right=left
        do while(right<=size(entries))
            if (entries(right)%file/=file) exit
            if (allocated(entries(right)%bindings)) n=n+size(entries(right)%bindings)
            right=right+1
        end do
        ok=.true.
        map%snapshot=view%snapshot
        map%linked=.true.
        if (n==0) return
        allocate(map%slot(size(view%lo)),source=0)
        allocate(map%answers(n))
        n=0
        units: do i=left,right-1
            if (.not.allocated(entries(i)%bindings)) cycle
            do j=1,size(entries(i)%bindings)
                associate(site=>entries(i)%unit%sites(j))
                    t=site%token
                    if (t<1.or.t>size(view%lo)) exit units
                    if (view%source_lo(t)/=site%offset) exit units
                    associate(label=>entries(i)%unit%spellings(site%first:site%last))
                        if (view%hi(t)-view%lo(t)/=len(label)) exit units
                        if (transfer(view%text(view%lo(t)+1:view%hi(t)),label)/=label) exit units
                    end associate
                    n=n+1
                    map%slot(t)=n
                    map%answers(n)=entries(i)%bindings(j)
                    associate(answer=>map%answers(n))
                        if (answer%owner>0) then
                            if (entries(answer%owner)%file/=file) answer%declaration=0
                        end if
                    end associate
                end associate
            end do
        end do units
        ok=n==size(map%answers)
        if (.not.ok) map=binding_map(answers=null())
    end subroutine

    subroutine link_calls(entries,emit_edges,cache)
        type(project_unit), intent(inout) :: entries(:)
        logical, intent(in) :: emit_edges
        type(lookup_cache), intent(inout) :: cache
        type(binding_result) :: answer
        integer :: i,j,n,k,scope,slot,h
        integer, allocatable :: queries(:),previous(:),heads(:),next(:)
        type(call_ref) :: edge
        character(:), allocatable :: key
        type(call_ref), allocatable :: edges(:)
        allocate(cache%visiting(size(entries)),source=.false.)
        ! Index ONLY/rename lists by local spelling, preserving every
        ! possible origin in source order for ambiguity checks.
        allocate(cache%imports(size(entries)))
        do i=2,size(entries)
            associate(items=>entries(i)%unit%imports,idx=>cache%imports(i))
                if (items%n<16) cycle
                allocate(idx%head(2*items%n+1),idx%next(items%n),source=0)
                do j=items%n,1,-1
                    associate(item=>items%list(j)%value)
                        slot=bucket(item(:index(item,':')-1),size(idx%head))
                    end associate
                    idx%next(j)=idx%head(slot)
                    idx%head(slot)=j
                end do
            end associate
        end do
        allocate(cache%results(256))
        do i=1,size(entries)
            associate(d=>entries(i)%unit)
                if (cache%typing.and.d%count==0.and..not.emit_edges) cycle
                ! Navigation retains imports and type references inside BLOCK.
                if ((entries(i)%root==0.and.d%kind/='block').or. &
                    (d%count==0.and.(entries(i)%root==i.or.d%kind=='block'))) then
                    allocate(entries(i)%calls(0),entries(i)%specifics(0))
                    cycle
                end if
                allocate(entries(i)%specifics(d%specifics%n))
                do j=1,d%specifics%n
                    entries(i)%specifics(j)=child(entries,entries(i)%parent,d%specifics%list(j)%value,.true.)
                end do
                allocate(edges(merge(d%count,0,emit_edges)),entries(i)%bindings(d%count))
                allocate(queries(2*d%count+1),source=0)
                allocate(previous(d%count))
                if (emit_edges) allocate(heads(2*d%count+1),next(d%count),source=0)
                n=0
                sites: do j=1,d%count
                    associate(site=>d%sites(j))
                        if (site%form=='D') cycle
                        key=lower(d%spellings(site%first:site%last))
                        scope=i-entries(i)%local+site%scope
                        ! Component names do not hide type names in the
                        ! enclosing scope (e.g. type(box) :: box).
                        if (site%form=='T'.and.d%kind=='type') scope=entries(i)%parent
                        ! Query identity includes BLOCK scope and call form.
                        ! Chain the first occurrences within this caller only.
                        h=modulo(ieor(bucket(key,size(queries)),scope),size(queries))+1
                        k=queries(h)
                        do while(k/=0)
                            associate(prior=>d%sites(k))
                                if (prior%scope==site%scope.and.prior%form==site%form) then
                                    if (lower(d%spellings(prior%first:prior%last))==key) then
                                        entries(i)%bindings(j)=entries(i)%bindings(k)
                                        cycle sites
                                    end if
                                end if
                            end associate
                            k=previous(k)
                        end do
                        previous(j)=queries(h)
                        queries(h)=j
                        if (index('VIET',site%form)>0) then
                            answer=resolve(entries,cache,scope,key,edge%origin,edge%remote)
                        else
                            answer=resolve(entries,cache,scope,key,edge%origin,edge%remote,site%form=='C')
                        end if
                        entries(i)%bindings(j)=answer
                        if (.not.emit_edges.or.index('CF',site%form)==0) cycle
                        edge%target=0
                        edge%ambiguous=answer%kind==ambiguous_binding
                        select case(answer%kind)
                        case (procedure_binding)
                            edge%target=answer%owner
                        case (ambiguous_binding,unbound,opaque_binding)
                            ! Retain diagnostic and unindexed-module references.
                        case default
                            cycle
                        end select
                        ! Collapse repeated references only after lexical lookup.
                        h=modulo(ieor(bucket(key,size(heads)),edge%target),size(heads))+1
                        k=heads(h)
                        do while(k/=0)
                            if (edges(k)%target==edge%target.and.lower(edges(k)%label)==key) then
                                if (edge%target/=0) cycle sites
                                if (edges(k)%ambiguous.eqv.edge%ambiguous) then
                                    if (edges(k)%origin==edge%origin.and.edges(k)%remote==edge%remote) cycle sites
                                end if
                            end if
                            k=next(k)
                        end do
                        n=n+1
                        next(n)=heads(h)
                        heads(h)=n
                        edge%label=d%spellings(site%first:site%last)
                        edges(n)=edge
                    end associate
                end do sites
                if (emit_edges) deallocate(heads,next)
                call ordered_calls(edges(:n),entries(i)%calls)
                deallocate(edges,queries,previous)
            end associate
        end do
    end subroutine

    ! Stable merge of integer indices avoids repeatedly copying strings.
    subroutine ordered_calls(edges,calls)
        type(call_ref), intent(inout) :: edges(:)
        type(call_ref), allocatable, intent(out) :: calls(:)
        integer, allocatable :: order(:),work(:)
        integer :: n,i,j,k,a,b,c,width
        n=size(edges)
        allocate(calls(n))
        if (n==0) return
        allocate(order(n),work(n))
        order=[(i,i=1,n)]
        width=1
        do while(width<n)
            do a=1,n,2*width
                b=min(n+1,a+width)
                c=min(n+1,b+width)
                i=a
                j=b
                do k=a,c-1
                    if (i<b.and.j<c) then
                        if (edges(order(i))%label<=edges(order(j))%label) then
                            work(k)=order(i)
                            i=i+1
                            cycle
                        end if
                    end if
                    if (j<c) then
                        work(k)=order(j)
                        j=j+1
                    else
                        work(k)=order(i)
                        i=i+1
                    end if
                end do
            end do
            order=work
            width=2*width
        end do
        do i=1,n
            associate(e=>edges(order(i)),out=>calls(i))
                out%target=e%target
                out%ambiguous=e%ambiguous
                call move_alloc(e%label,out%label)
                call move_alloc(e%origin,out%origin)
                call move_alloc(e%remote,out%remote)
            end associate
        end do
    end subroutine

    integer function child(entries,parent,name,specific,include_types) result(idx)
        type(project_unit), intent(in) :: entries(:)
        integer, intent(in) :: parent
        character(*), intent(in) :: name
        logical, intent(in) :: specific
        logical, optional, intent(in) :: include_types
        integer :: h,next
        idx=0
        next=entries(parent)%first_child
        if (allocated(entries(parent)%children)) then
            associate(head=>entries(parent)%children%slot)
                next=head(bucket(name,size(head)))
            end associate
        end if
        do while(next/=0)
            h=next
            next=entries(h)%next_sibling
            if (entries(h)%key/=name) cycle
            select case(entries(h)%unit%kind)
            case ('type')
                if (present(include_types)) then
                    if (include_types.and.idx==0) idx=h
                end if
                cycle
            case ('interface')
                if (specific) cycle
                idx=h
                return
            case default
                idx=h
            end select
        end do
    end function

    logical function published(entries,idx)
        type(project_unit), intent(in) :: entries(:)
        integer, intent(in) :: idx
        integer :: parent
        parent=entries(idx)%parent
        published=.false.
        if (parent==0) return
        published=parent==entries(idx)%root.and.visible(entries(parent)%unit,entries(idx)%key)
    end function

    ! A diamond of USE statements must not walk every path to the same
    ! export. Cache misses too, but never a cycle-truncated search.
    recursive function exported(entries,cache,m,name,via,remote,incomplete) result(answer)
        type(project_unit), intent(in) :: entries(:)
        type(lookup_cache), intent(inout) :: cache
        integer, intent(in) :: m
        character(*), intent(in) :: name
        character(:), allocatable, intent(out) :: via,remote
        logical, intent(out) :: incomplete
        type(binding_result) :: answer
        integer :: h,i,cycles
        type(lookup_result), allocatable :: more(:)
        h=m
        do i=1,len(name)
            h=ieor(ishftc(h,5),iachar(name(i:i)))
        end do
        h=iand(h,ubound(cache%heads,1))
        i=cache%heads(h)
        do while(i/=0)
            associate(r=>cache%results(i))
                if (r%scope==m.and.r%name==name) then
                    answer=r%answer
                    via=r%via
                    remote=r%remote
                    incomplete=r%incomplete
                    return
                end if
                i=r%next
            end associate
        end do
        cycles=cache%cycles
        cache%visiting(m)=.true.
        answer=resolve(entries,cache,m,name,via,remote,incomplete=incomplete)
        cache%visiting(m)=.false.
        if (cycles/=cache%cycles) return
        i=cache%count+1
        if (i>size(cache%results)) then
            allocate(more(2*cache%count))
            more(:cache%count)=cache%results
            call move_alloc(more,cache%results)
        end if
        cache%results(i)=lookup_result(name,via,remote,answer,m,cache%heads(h),incomplete)
        cache%heads(h)=i
        cache%count=i
    end function

    recursive function resolve(entries,cache,idx,name,source,symbol,called,import_scope,incomplete) result(answer)
        type(project_unit), intent(in) :: entries(:)
        type(lookup_cache), intent(inout) :: cache
        integer, intent(in) :: idx
        character(*), intent(in) :: name
        character(:), allocatable, intent(out) :: source,symbol
        logical, optional, intent(in) :: called
        integer, optional, intent(out) :: import_scope
        ! A missing wildcard provider may export the queried name. Keep
        ! that uncertainty separate from positive data/navigation answers.
        logical, optional, intent(out) :: incomplete
        logical :: partial
        type(binding_result) :: answer,imported
        integer :: scope,h,m,b,c,candidate,wildcards,slot,next
        character(:), allocatable :: module_name,via,remote_name
        answer=binding_result()
        source=''
        symbol=''
        scope=idx
        if (present(import_scope)) import_scope=0
        if (present(incomplete)) incomplete=.false.
        do while(scope>1)
            associate(d=>entries(scope)%unit)
                slot=d%objects%locate(name)
                if (d%args%has(name)) then
                    answer=binding_result(indirect_binding,scope)
                    if (slot>0) then
                        associate(facts=>d%facts(slot))
                            answer=binding_result(data_binding,scope,slot,facts%numeric,facts%declaration)
                            if (facts%indirect.or.d%externals%has(name)) answer%kind=indirect_binding
                        end associate
                    end if
                    return
                end if
                if (d%intrinsics%has(name)) then
                    answer=binding_result(intrinsic_binding,scope)
                    return
                end if
                if (d%externals%has(name)) then
                    answer=binding_result(procedure_binding,child(entries,1,name,.true.))
                    if (slot>0) answer%numeric=d%facts(slot)%numeric
                    return
                end if
                if (slot/=0) then
                    associate(facts=>d%facts(slot))
                        answer=binding_result(data_binding,scope,slot,facts%numeric,facts%declaration)
                        if (facts%indirect) answer%kind=indirect_binding
                        ! A type-only declaration can specify an external
                        ! function's result. Never override explicit shape.
                        if (facts%scalar_type_only.and.scope==idx.and.present(called)) then
                            if (.not.called) then
                                candidate=child(entries,1,name,.true.)
                                if (candidate>0) then
                                    if (entries(candidate)%unit%kind=='function') &
                                        answer=binding_result(procedure_binding,candidate,numeric=facts%numeric)
                                end if
                            end if
                        end if
                    end associate
                    return
                end if
                candidate=child(entries,scope,name,.false.,include_types=.true.)
                if (candidate/=0) then
                    answer=binding_result(procedure_binding,candidate,numeric=entries(candidate)%unit%result_numeric)
                    if (entries(candidate)%unit%kind=='type') answer%kind=type_binding
                    return
                end if
                if (entries(scope)%key==name.and.entries(scope)%root/=scope.and. &
                    d%kind/='type'.and.d%kind/='interface') then
                    answer=binding_result(procedure_binding,scope,numeric=d%result_numeric)
                    return
                end if
                wildcards=0
                if (allocated(d%uses)) wildcards=size(d%uses)
                next=1
                associate(idx=>cache%imports(scope))
                    if (allocated(idx%head)) then
                        next=idx%head(bucket(name,size(idx%head)))
                        if (next==0) next=d%imports%n+1
                    end if
                end associate
                do while(next<=d%imports%n+wildcards)
                    h=next
                    next=h+1
                    if (h<=d%imports%n) then
                        if (allocated(cache%imports(scope)%next)) then
                            next=cache%imports(scope)%next(h)
                            if (next==0) next=d%imports%n+1
                        end if
                        associate(item=>d%imports%list(h)%value)
                            b=index(item,':')
                            if (item(:b-1)/=name) cycle
                            c=index(item,':',back=.true.)
                            module_name=item(b+1:c-1)
                            symbol=item(c+1:)
                        end associate
                    else
                        associate(use_stmt=>d%uses(h-d%imports%n))
                            if (use_stmt%excluded%has(name)) cycle
                            module_name=use_stmt%module_name
                        end associate
                        symbol=name
                    end if
                    m=cache%modules%locate(module_name)
                    if (m==0) then
                        if (h>d%imports%n) then
                            if (d%uses(h-d%imports%n)%standard) cycle
                            if (present(incomplete)) incomplete=.true.
                            cycle
                        end if
                        if (present(import_scope)) import_scope=scope
                        source=module_name
                        answer=binding_result(opaque_binding)
                        return
                    end if
                    m=cache%module_id(m)
                    if (m==0) then
                        if (present(import_scope)) import_scope=scope
                        answer=binding_result(ambiguous_binding)
                        return
                    end if
                    if (.not.visible(entries(m)%unit,symbol)) then
                        if (.not.cache%typing.or.h>d%imports%n) cycle
                        if (present(import_scope)) import_scope=scope
                        answer=binding_result(opaque_binding)
                        return
                    end if
                    if (cache%visiting(m)) then
                        cache%cycles=cache%cycles+1
                        cycle
                    end if
                    imported=exported(entries,cache,m,symbol,via,remote_name,partial)
                    if (present(incomplete).and.partial) incomplete=.true.
                    if (len(via)>0.and..not.cache%typing) then
                        source=via
                        symbol=remote_name
                        answer=imported
                        return
                    end if
                    if (imported%kind==unbound) then
                        if (.not.cache%typing.or.h>d%imports%n) cycle
                        imported=binding_result(opaque_binding)
                    end if
                    if (present(import_scope)) import_scope=scope
                    if (answer%kind/=unbound) then
                        if (answer%kind/=imported%kind.or.answer%owner/=imported%owner.or.answer%entity/=imported%entity) then
                            answer=binding_result(ambiguous_binding)
                            return
                        end if
                    end if
                    answer=imported
                end do
                if (answer%kind/=unbound) return
            end associate
            scope=entries(scope)%parent
        end do
        if (entries(idx)%root==idx.or..not.present(called)) return
        ! A global definition alone cannot override an intrinsic function.
        ! CALL, however, can refer to an external subroutine named MAX.
        if (intrinsic_name(name)) then
            answer=binding_result(intrinsic_binding)
            if (.not.called) return
            candidate=child(entries,1,name,.true.)
            if (candidate==0) return
            if (entries(candidate)%unit%kind/='subroutine') return
            select case(name)
            case ('cpu_time','date_and_time','event_query','execute_command_line','get_command', &
                  'get_command_argument','get_environment_variable','move_alloc','mvbits','random_init', &
                  'random_number','random_seed','system_clock','co_broadcast','co_max','co_min','co_reduce','co_sum')
                return
            end select
            if (index(name,'atomic_')==1) return
            answer=binding_result(procedure_binding,candidate)
        else
            candidate=child(entries,1,name,.false.)
            if (candidate/=0) answer=binding_result(procedure_binding,candidate,numeric=entries(candidate)%unit%result_numeric)
        end if
    end function
end module
