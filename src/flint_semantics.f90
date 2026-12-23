! Statement numbers and regions refer to the primary file. Tree nodes
! refer to the composed context when project-owned includes participate.
module flint_semantics
    use flint_analysis, only: analysis_file
    use flint_source, only: line_map
    use syntax, only: statement, classify
    use expansion, only: semantic_source
    use declarations, only: span
    use project, only: project_lookup
    use expression_regions, only: expression_region, region_list, collect_regions
    use expressions, only: expression_tree, read_expression, bind_references, name_node, reference_node, literal_node, add, subtract
    use symbols, only: local_names, declared_shape, declared_entity, data_binding
    use expression_types, only: type_fact, reference_binding, association_table, collect_associations, infer_types
    use expression_access, only: classify_access, statement_access, writer_table, access_label, reason_label, dependency_kind
    implicit none
    private
    public :: semantic_index, analysis_file, region_list, expression_tree, type_fact, reference_binding, statement_access
    public :: access_label, reason_label, dependency_kind
    public :: name_node, reference_node, literal_node, add, subtract, data_binding, span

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
        procedure :: count
        procedure :: spelling
        procedure :: location
        procedure :: entity_count
        procedure :: declarator
        procedure :: declaration
        procedure :: regions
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
        if (self%typed) then
            call self%names%build(self%scopes,self%context%hash,self%context)
        else
            call self%names%build(self%scopes,self%context%hash)
        end if
        call collect_associations(self%context,self%scopes,self%names,self%aliases,lookup)
    end subroutine

    integer function count(self)
        class(semantic_index), intent(in) :: self
        count=size(self%file%source%index%view%stmt)-1
    end function

    function spelling(self,t) result(word)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: t
        character(:), allocatable :: word
        associate(v=>self%context)
            if (t<1.or.t>size(v%lo)) error stop 'flint_semantics: token index out of range'
            word=transfer(v%text(v%lo(t)+1:v%hi(t)),repeat(' ',v%hi(t)-v%lo(t)))
        end associate
    end function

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

    subroutine declarator(self,s,k,t,shape,primary)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s,k
        integer, intent(out) :: t
        type(span), intent(out) :: shape
        logical, optional, intent(in) :: primary
        integer :: current,shift
        logical :: original
        if (k<1.or.k>self%entity_count(s)) error stop 'flint_semantics: entity index out of range'
        original=.false.
        if (present(primary)) original=primary
        if (original.or..not.self%trees) then
            t=self%items(s)%decl%entities(k)%tokens%first
            shape=declared_shape(self%file%source%index%view,self%items,declared_entity(self%items,s,k))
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

    subroutine expression(self,s,region,tree,facts,bindings,access,selectors)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(expression_region), intent(in) :: region
        type(expression_tree), intent(inout) :: tree
        type(type_fact), allocatable, intent(inout) :: facts(:)
        type(reference_binding), allocatable, intent(inout) :: bindings(:)
        integer, allocatable, optional, intent(inout) :: access(:)
        logical, allocatable, optional, intent(inout) :: selectors(:)
        integer :: current,shift,scope
        if (.not.self%trees) error stop 'flint_semantics: build with trees enabled'
        if (present(access).neqv.present(selectors)) error stop 'flint_semantics: pass both access and selectors'
        if (present(access).and..not.self%typed) error stop 'flint_semantics: access requires types'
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
                call infer_types(v,tree,self%scopes,scope,self%names,facts,a,self%lookup,bindings,present(access))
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
