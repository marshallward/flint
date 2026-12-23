! Statement numbers and regions refer to the primary file. Tree nodes
! refer to the composed context when project-owned includes participate.
module flint_semantics
    use flint_lexical, only: lexical_form, describe_token
    use flint_analysis, only: analysis_file, analysis_set
    use bulk_scanner, only: folded_code, lower
    use flint_source, only: line_map
    use syntax, only: statement, classify
    use expansion, only: semantic_source
    use declarations, only: span
    use project, only: project_lookup
    use expression_regions, only: expression_region, region_list, collect_regions
    use concurrent_syntax, only: concurrent_header, concurrent_control, locality_spec, read_concurrent
    use coarray_syntax, only: cobound, coshape_spec, declaration_coshape, read_coshape
    use expressions, only: expression_tree, read_expression, bind_references, name_node, reference_node, literal_node, add, subtract
    use expressions, only: component_node, triplet_node, coindexed_node, image_node, stat_node, team_node, &
                           team_number_node, notify_node, multiple_node, multiple_triplet_node, node_label
    use symbols, only: local_names, declared_shape, declared_entity, data_binding
    use symbols, only: complex_part_binding, type_parameter_binding
    use expression_types, only: type_fact, reference_binding, association_table, collect_associations, infer_types
    use expression_access, only: classify_access, statement_access, writer_table, access_label, reason_label, dependency_kind
    use expression_access, only: image_token
    implicit none
    private
    public :: semantic_index, analysis_file, region_list, expression_tree, type_fact, reference_binding, statement_access
    public :: access_label, reason_label, dependency_kind
    public :: image_token
    public :: name_node, reference_node, literal_node, add, subtract, data_binding, span
    public :: complex_part_binding, type_parameter_binding
    public :: component_node, triplet_node, coindexed_node, image_node, stat_node, team_node, &
              team_number_node, notify_node, multiple_node, multiple_triplet_node, node_label
    public :: concurrent_header, concurrent_control, locality_spec
    public :: cobound, coshape_spec
    public :: lexical_form

    type semantic_index
        type(analysis_file), pointer :: file=>null()
        type(semantic_source), pointer :: context=>null()
        type(statement), allocatable :: items(:),combined(:)
        type(statement), pointer :: scopes(:)=>null()
        type(project_lookup), pointer :: lookup=>null()
        type(local_names), private :: names
        type(association_table), private :: aliases
        logical, private :: typed,trees
        type(line_map), allocatable, private :: lines
    contains
        procedure :: build
        procedure :: capture_declarations
        procedure :: resolve_declarations
        procedure :: count
        procedure :: spelling
        procedure :: lexical
        procedure :: read_token
        procedure :: location
        procedure :: entity_count
        procedure :: declarator
        procedure :: declaration
        procedure :: regions
        procedure :: concurrent
        procedure :: may_subscript
        procedure :: translate
        procedure :: expression
        procedure :: dependencies
    end type
    type, public :: dependency_cursor
        private
        type(writer_table) :: writers
        integer :: previous=0
        type(expression_tree) :: tree
        type(type_fact), allocatable :: facts(:)
        type(reference_binding), allocatable :: bindings(:)
        integer, allocatable :: access(:)
        logical, allocatable :: selectors(:)
    end type
contains
    ! Reuse the classification already done by the summary pass. This is
    ! the primary (uncomposed) declaration view, without expression trees.
    subroutine capture_declarations(self,file,project,i,ok)
        class(semantic_index), target, intent(out) :: self
        type(analysis_file), target, intent(in) :: file
        type(analysis_set), intent(inout) :: project
        integer, intent(in) :: i
        logical, intent(out) :: ok
        call project%capture(i,file,ok,types=.true.,operands=.false.,statements=self%items)
        if (.not.ok) return
        self%file=>file
        self%context=>file%source%index%view
        self%scopes=>self%items
        self%trees=.false.
        self%typed=.false.
    end subroutine

    subroutine build(self,file,trees,types,lookup)
        class(semantic_index), target, intent(out) :: self
        type(analysis_file), target, intent(in) :: file
        logical, optional, intent(in) :: trees,types
        type(project_lookup), optional, target, intent(inout) :: lookup
        if (.not.allocated(file%source%index%view%stmt)) error stop 'flint_semantics: semantic view required'
        self%file=>file
        self%trees=.true.
        self%typed=.true.
        if (present(trees)) self%trees=trees
        if (present(types)) self%typed=types
        if (present(lookup)) self%lookup=>lookup
        self%context=>file%source%index%view
        associate(v=>self%context)
            call classify(v%text,v%lo,v%hi,v%hash,v%stmt,v%units,self%items)
        end associate
        self%scopes=>self%items
        if (.not.self%trees) return
        if (allocated(file%joined%stmt)) then
            self%context=>file%joined
            associate(v=>self%context)
                call classify(v%text,v%lo,v%hi,v%hash,v%stmt,v%units,self%combined)
            end associate
            self%scopes=>self%combined
        end if
        call prepare_names(self)
    end subroutine

    ! Continue from capture_declarations after project linking, while the
    ! same primary source and classification are still alive.
    subroutine resolve_declarations(self,lookup)
        class(semantic_index), intent(inout) :: self
        type(project_lookup), target, intent(inout) :: lookup
        if (.not.associated(self%file)) error stop 'flint_semantics: no declaration index'
        if (self%trees.or.allocated(self%file%joined%stmt)) error stop 'flint_semantics: expected primary declarations'
        self%lookup=>lookup
        self%trees=.true.
        self%typed=.true.
        call prepare_names(self)
    end subroutine

    subroutine prepare_names(self)
        class(semantic_index), intent(inout) :: self
        if (self%typed) then
            call self%names%build(self%scopes,self%context%hash,self%context)
        else
            call self%names%build(self%scopes,self%context%hash)
        end if
        call collect_associations(self%context,self%scopes,self%names,self%aliases,self%lookup)
    end subroutine

    integer function count(self)
        class(semantic_index), intent(in) :: self
        count=size(self%file%source%index%view%stmt)-1
    end function

    subroutine lexical(self,t,form,label)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: t
        type(lexical_form), intent(out) :: form
        logical, optional, intent(in) :: label
        associate(v=>self%context)
            call describe_token(v%text,v%lo,v%hi,v%stmt,t,form,label)
        end associate
    end subroutine

    function spelling(self,t) result(word)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: t
        character(:), allocatable :: word
        call self%read_token(t,word)
    end function

    ! Caller-owned storage avoids shared compiler-generated character
    ! result lengths in threaded clients and can reuse equal-sized buffers.
    subroutine read_token(self,t,word)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: t
        character(:), allocatable, intent(inout) :: word
        integer :: j,n
        associate(v=>self%context)
            if (t<1.or.t>size(v%lo)) error stop 'flint_semantics: token index out of range'
            n=v%hi(t)-v%lo(t)
            if (allocated(word)) then
                if (len(word)/=n) deallocate(word)
            end if
            if (.not.allocated(word)) allocate(character(n) :: word)
            do j=1,n
                word(j:j)=v%text(v%lo(t)+j)
            end do
        end associate
    end subroutine

    ! Locate a context token in the primary source. Exact means its
    ! physical cover spells the token verbatim, not that it is editable.
    subroutine location(self,t,row,col,exact)
        class(semantic_index), intent(inout) :: self
        integer, intent(in) :: t
        integer, intent(out) :: row,col
        logical, optional, intent(out) :: exact
        integer :: primary,a,b
        if (t<1.or.t>size(self%context%lo)) error stop 'flint_semantics: token index out of range'
        primary=t
        if (allocated(self%file%joined%stmt).and.self%trees) primary=self%file%mapping%original_token(t)
        row=0
        col=0
        if (present(exact)) exact=.false.
        if (primary==0) return
        associate(v=>self%file%source%index%view,raw=>self%file%source%text)
            a=v%source_lo(primary)
            b=v%source_hi(primary)
            if (.not.allocated(self%lines)) then
                allocate(self%lines)
                call self%lines%build(raw)
            end if
            call self%lines%locate(a,row,col)
            if (present(exact)) then
                if (b-a==v%hi(primary)-v%lo(primary)) exact=all(raw(a+1:b)==v%text(v%lo(primary)+1:v%hi(primary)))
            end if
        end associate
    end subroutine

    integer function entity_count(self,s)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        entity_count=0
        if (.not.allocated(self%items(s)%decl)) return
        if (allocated(self%items(s)%decl%entities)) entity_count=size(self%items(s)%decl%entities)
    end function

    subroutine declarator(self,s,k,t,shape,primary,coshape)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s,k
        integer, intent(out) :: t
        type(span), intent(out) :: shape
        logical, optional, intent(in) :: primary
        type(coshape_spec), optional, intent(out) :: coshape
        integer :: current,shift
        logical :: original
        if (k<1.or.k>self%entity_count(s)) error stop 'flint_semantics: entity index out of range'
        original=.false.
        if (present(primary)) original=primary
        if (original.or..not.self%trees) then
            t=self%items(s)%decl%entities(k)%tokens%first
            shape=declared_shape(self%file%source%index%view,self%items,declared_entity(self%items,s,k))
            if (present(coshape)) then
                associate(v=>self%file%source%index%view)
                    call read_coshape(v,declaration_coshape(v,self%items(s)%decl,k),coshape)
                end associate
            end if
            return
        end if
        call self%translate(s,current,shift)
        if (current==0) then
            t=0
            shape=span()
            return
        end if
        t=self%scopes(current)%decl%entities(k)%tokens%first
        shape=declared_shape(self%context,self%scopes,declared_entity(self%scopes,current,k))
        if (present(coshape)) call read_coshape(self%context, &
            declaration_coshape(self%context,self%scopes(current)%decl,k),coshape)
    end subroutine

    subroutine declaration(self,binding,file,t)
        class(semantic_index), intent(in) :: self
        type(reference_binding), intent(in) :: binding
        integer, intent(out) :: file,t
        file=0
        t=binding%declaration_token
        if (t==0.and.associated(self%lookup)) &
            call self%lookup%object_origin(binding%object_owner,binding%object_slot,file,t)
    end subroutine

    ! Cheap necessary condition for a subscript starting with a specified
    ! single-letter name. Calls and other comma lists can also match.
    logical function may_subscript(self,s,letters,region) result(found)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        character(*), intent(in) :: letters
        type(expression_region), optional, intent(in) :: region
        integer :: first,last,t
        character(len(letters)) :: keys
        found=.false.
        keys=lower(letters)
        associate(v=>self%file%source%index%view)
            first=v%stmt(s)+1
            last=v%stmt(s+1)
            if (present(region)) then
                first=region%tokens%first
                last=region%tokens%last
            end if
            do t=first+1,last-1
                if (v%hash(t)==0.or.v%hi(t)-v%lo(t)/=1) cycle
                if (v%hi(t-1)-v%lo(t-1)/=1) cycle
                select case(v%text(v%hi(t-1)))
                case ('(',',')
                    if (index(keys,achar(folded_code(v%text(v%hi(t)))))==0) cycle
                    found=.true.
                    return
                end select
            end do
        end associate
    end function

    subroutine concurrent(self,s,header)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(concurrent_header), intent(out) :: header
        call read_concurrent(self%file%source%index%view,s,self%items(s),header)
    end subroutine

    subroutine regions(self,s,list,access)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(region_list), intent(inout) :: list
        logical, optional, intent(in) :: access
        call collect_regions(self%file%source%index%view,s,self%items(s),list,access)
    end subroutine

    subroutine translate(self,s,current,shift)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        integer, intent(out) :: current,shift
        current=s
        shift=0
        if (allocated(self%file%joined%stmt)) call self%file%mapping%translate(s,current,shift)
    end subroutine

    subroutine expression(self,s,region,tree,facts,bindings,access,selectors,resolve_data)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(expression_region), intent(in) :: region
        type(expression_tree), intent(inout) :: tree
        type(type_fact), allocatable, intent(inout) :: facts(:)
        type(reference_binding), allocatable, intent(inout) :: bindings(:)
        integer, allocatable, optional, intent(inout) :: access(:)
        logical, allocatable, optional, intent(inout) :: selectors(:)
        logical, optional, intent(in) :: resolve_data
        logical :: track
        integer :: current,shift,scope
        if (.not.self%trees) error stop 'flint_semantics: build with trees enabled'
        if (present(access).neqv.present(selectors)) error stop 'flint_semantics: pass both access and selectors'
        track=present(access)
        if (present(resolve_data)) track=track.or.resolve_data
        if (track.and..not.self%typed) error stop 'flint_semantics: resolving data requires types'
        call self%translate(s,current,shift)
        scope=self%scopes(current)%scope
        associate(v=>self%context,r=>region%tokens,role=>region%role,a=>self%aliases)
            call read_expression(v,span(r%first+shift,r%last+shift),tree,argument=role=='argument')
            if (a%count>0) then
                call bind_references(v,tree,self%scopes,scope,self%names,aliases=a%names(:a%count))
            else
                call bind_references(v,tree,self%scopes,scope,self%names)
            end if
            if (self%typed) then
                call infer_types(v,tree,self%scopes,scope,self%names,facts,a,self%lookup,bindings,track)
                if (role=='callee'.and.associated(self%lookup).and.tree%root/=0) then
                    associate(root=>tree%nodes(tree%root))
                        if (root%kind==name_node) bindings(tree%root)%project_subroutine= &
                            self%lookup%specific_procedure(v,scope,root%token,'subroutine')
                    end associate
                end if
                if (present(access).and.tree%root/=0) call classify_access(tree,bindings,role,access,selectors)
            end if
        end associate
    end subroutine

    subroutine dependencies(self,s,list,uses,cursor,track_writes)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(region_list), intent(in) :: list
        type(statement_access), intent(inout) :: uses
        type(dependency_cursor), optional, target, intent(inout) :: cursor
        logical, optional, intent(in) :: track_writes
        type(dependency_cursor), target :: local
        type(dependency_cursor), pointer :: work
        integer :: k,current,shift
        work=>local
        if (present(cursor)) work=>cursor
        call uses%reset()
        do k=1,list%count
            call self%expression(s,list%items(k),work%tree,work%facts,work%bindings,work%access,work%selectors)
            if (work%tree%root==0) then
                uses%parsed=.false.
            else
                call uses%append(work%tree,work%bindings,work%facts,list%items(k)%role,work%access,work%selectors)
            end if
        end do
        if (.not.present(cursor)) return
        if (present(track_writes)) then
            if (.not.track_writes) return
        end if
        call self%translate(s,current,shift)
        if (current/=cursor%previous+1) cursor%writers%barrier=s-1
        call cursor%writers%connect(uses,s,size(self%context%hash),self%items(s)%kind=='assignment'.and. &
            list%coverage=='complete'.and.self%items(s)%code==self%file%source%index%view%stmt(s)+1)
        cursor%previous=current
    end subroutine
end module
