! Statement numbers and regions refer to the primary file. Tree nodes
! refer to the composed context when project-owned includes participate.
module flint_semantics
    use flint_lexical, only: lexical_form, describe_token
    use flint_analysis, only: analysis_file, analysis_set
    use bulk_scanner, only: folded_code, lower
    use flint_source, only: line_map
    use syntax, only: statement, classify
    use expansion, only: semantic_source
    use declarations, only: span, token_word=>spelling, group_end
    use project, only: project_lookup
    use expression_regions, only: expression_region, region_list, collect_regions, implied_do_spec
    use concurrent_syntax, only: concurrent_header, concurrent_control, locality_spec, read_concurrent
    use coarray_syntax, only: cobound, coshape_spec, declaration_coshape, read_coshape
    use format_syntax, only: format_spec, format_item, read_format
    use array_specs, only: array_spec, dimension_spec, read_array_spec
    use scope_syntax, only: scope_parts, construct_link, read_parts, statement_candidate
    use statement_forms, only: statement_form, syntax_part, read_form
    use expression_requirements, only: expression_requirement, read_requirement
    use expressions, only: expression_tree, read_expression, name_node, reference_node, literal_node, add, subtract
    use expression_bindings, only: bind_references, collect_association_names
    use expressions, only: component_node, triplet_node, coindexed_node, image_node, stat_node, team_node, &
                           team_number_node, notify_node, multiple_node, multiple_triplet_node, node_label
    use symbols, only: local_names, declared_shape, declared_entity, data_binding
    use symbols, only: complex_part_binding, type_parameter_binding
    use expression_types, only: type_fact, reference_binding, association_table, collect_associations, infer_types
    use expression_access, only: classify_access, statement_access, writer_table, access_label, reason_label, dependency_kind
    use expression_access, only: image_token
    use flint_roles, only: role_argument, role_callee
    use flint_statements, only: stmt_assignment, stmt_entry, stmt_format, stmt_function, stmt_interface, stmt_module, &
        stmt_procedure, stmt_program, stmt_submodule, stmt_subroutine, stmt_type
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
    public :: format_spec, format_item
    public :: implied_do_spec
    public :: scope_parts, construct_link, statement_form, syntax_part, array_spec, dimension_spec
    public :: expression_requirement, expression_region
    type, public :: header_spec
        integer :: rule=0,name=0,result_name=0,ancestor=0,parent=0
        type(span) :: prefix,arguments,binding,generic,body
        logical :: complete=.false.,candidate=.false.
    end type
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
        procedure :: format
        procedure :: header
        procedure :: form
        procedure :: parts
        procedure :: shape
        procedure :: requirement
        procedure :: concurrent
        procedure :: may_subscript
        procedure :: translate
        procedure :: parse
        procedure, private :: bind_records, bind_kinds
        generic :: bind => bind_records, bind_kinds
        procedure :: infer
        procedure, nopass :: effects => classify_access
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
            call collect_associations(self%context, self%scopes, self%names, self%aliases, self%lookup)
        else
            call self%names%build(self%scopes,self%context%hash)
            call collect_association_names(self%context, self%scopes, self%aliases%names, self%aliases%count)
        end if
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

    ! Primary token spans for unit and procedure headers. R1547 shares
    ! its syntax with assignment: retain that ambiguity for callers.
    subroutine header(self,s,h)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(header_spec), intent(out) :: h
        integer :: a,b,j,t,r
        integer :: kind
        associate(v=>self%file%source%index%view,item=>self%items(s))
            a=item%code
            b=v%stmt(s+1)
            if (a>b) return
            kind=item%kind
            h%name=item%name
            select case(kind)
            case (stmt_program, stmt_module, stmt_submodule)
                h%rule=1402
                if (kind == stmt_module) h%rule = 1405
                if (kind == stmt_submodule) then
                    h%rule=1417
                    if (b/=a+4.and.b/=a+6) return
                    if (word(a+1)/='('.or.word(b-1)/=')'.or.v%hash(a+2)==0) return
                    h%ancestor=a+2
                    if (b==a+6) then
                        if (word(a+3)/=':'.or.v%hash(a+4)==0) return
                        h%parent=a+4
                    end if
                else if (b/=a+1) then
                    return
                end if
                h%complete=h%name==b.and.v%hash(b)/=0
                return
            case (stmt_interface)
                h%rule=1503
                h%name=0
                if (word(a)=='abstract') then
                    h%complete=b==a+1
                else if (a==b) then
                    h%complete=.true.
                else
                    h%generic=span(a+1,b)
                    if (b==a+1) h%name=b
                    h%complete=v%hash(a+1)/=0.and.(b==a+1.or.ending(a+2)==b)
                end if
                return
            case (stmt_procedure)
                if (self%items(item%scope)%kind == stmt_type) then
                    h%rule=749
                    t=a+1
                    if (word(t)=='(') then
                        r=ending(t)
                        if (r/=t+2) return
                        h%generic=span(t+1,t+1)
                        t=r+1
                    end if
                    if (word(t)==',') then
                        j=t
                        do while(t<=b)
                            if (word(t)=='::') exit
                            t=t+1
                        end do
                        if (t<=j+1.or.t>b) return
                        h%prefix=span(j+1,t-1)
                    end if
                    if (word(t)=='::') t=t+1
                    if (t>b) return
                    h%arguments=span(t,b)
                    do
                        if (t>b) return
                        if (v%hash(t)==0) return
                        t=t+1
                        if (word(t)=='=>') then
                            if (t>=b.or.word(h%arguments%first-1)/='::') return
                            if (v%hash(t+1)==0) return
                            t=t+2
                        end if
                        if (t>b) exit
                        if (word(t)/=',') return
                        t=t+1
                    end do
                    h%complete=.true.
                    return
                end if
                if (item%name>0.and.item%closing>0) then
                    h%rule=1542
                    h%complete=h%name==b
                    return
                end if
                if (word(a)=='module') a=a+1
                if (word(a)/='procedure') return
                t=a+1
                if (word(t)=='::') t=t+1
                if (t>b) return
                h%rule=1506
                h%arguments=span(t,b)
                h%complete=names(t,b,.false.)
                return
            case (stmt_function, stmt_subroutine, stmt_entry)
                h%rule = merge(1533, 1538, kind == stmt_function)
                if (kind == stmt_entry) then
                    h%rule=1544
                    h%name=a+1
                end if
                if (h%name<=a.or.h%name>b) return
                if (v%hash(h%name)==0) return
                if (h%name>a+1) h%prefix=span(a,h%name-2)
            case (stmt_assignment)
                if (.not.statement_candidate(v,self%items,s)) return
                r=ending(a+1)
                h%rule=1547
                h%candidate=.true.
                h%name=a
                h%arguments=span(a+1,r)
                h%body=span(r+2,b)
                h%complete=.true.
                return
            case default
                return
            end select
            t=h%name+1
            if (word(t)=='(') then
                r=ending(t)
                if (r==0) return
                if (.not. names(t+1, r-1, kind /= stmt_function)) return
                h%arguments=span(t,r)
                t=r+1
            else if (kind == stmt_function) then
                return
            end if
            do while(t<=b)
                r=ending(t+1)
                if (r==0) return
                select case(word(t))
                case ('result')
                    if (kind == stmt_subroutine .or. h%result_name /= 0 .or. r /= t + 3) return
                    if (v%hash(t+2)==0) return
                    h%result_name=t+2
                case ('bind')
                    if (h%binding%first/=0.or.word(t+2)/='c') return
                    if (r/=t+3) then
                        if (r<t+7.or.word(t+3)/=','.or.word(t+4)/='name'.or.word(t+5)/='=') return
                    end if
                    h%binding=span(t,r)
                case default
                    return
                end select
                t=r+1
            end do
            h%complete=.true.
        end associate
    contains
        function word(i) result(w)
            integer, intent(in) :: i
            character(16) :: w
            w=''
            associate(v=>self%file%source%index%view)
                if (i>0.and.i<=b) w=token_word(v%text,v%lo,v%hi,i)
            end associate
        end function
        integer function ending(i)
            integer, intent(in) :: i
            ending=0
            associate(v=>self%file%source%index%view)
                if (word(i)=='(') ending=group_end(v%text,v%lo,v%hi,i,b)
            end associate
        end function
        logical function names(first,last,star)
            integer, intent(in) :: first,last
            logical, intent(in) :: star
            integer :: i
            names=first==last+1
            if (first>last.or.mod(last-first,2)/=0) return
            do i=first,last,2
                if (self%file%source%index%view%hash(i)==0.and..not.(star.and.word(i)=='*')) return
                if (i>first.and.word(i-1)/=',') return
            end do
            names=.true.
        end function
    end subroutine

    subroutine requirement(self,s,region,expected)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(expression_region), intent(in) :: region
        type(expression_requirement), intent(out) :: expected
        call read_requirement(self%file%source%index%view,self%items(s),region,expected)
    end subroutine

    subroutine form(self,s,detail)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(statement_form), intent(out) :: detail
        type(header_spec) :: h
        call read_form(self%file%source%index%view,self%items,s,detail)
        select case(self%items(s)%kind)
        case (stmt_program, stmt_module, stmt_submodule, stmt_function, stmt_subroutine, stmt_entry)
            call self%header(s,h)
            detail%rule=h%rule
            detail%complete=h%complete
            if (h%prefix%first/=0) then
                allocate(detail%parts(1))
                detail%count=1
                detail%parts(1)=syntax_part('prefix',1529,h%prefix,span())
            end if
        end select
    end subroutine

    subroutine parts(self,s,layout)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(scope_parts), intent(out) :: layout
        call read_parts(self%file%source%index%view,self%items,s,layout)
    end subroutine

    subroutine shape(self,s,k,spec)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s,k
        type(array_spec), intent(out) :: spec
        type(span) :: tokens
        integer :: i,t
        logical :: deferred
        if (k<1.or.k>self%entity_count(s)) return
        call self%declarator(s,k,t,tokens,primary=.true.)
        if (tokens%first==0) return
        associate(d=>self%items(s)%decl,v=>self%file%source%index%view)
            deferred=d%is_pointer
            do i=1,size(d%attributes)
                if (token_word(v%text,v%lo,v%hi,d%attributes(i)%first)=='allocatable') deferred=.true.
            end do
            call read_array_spec(v,tokens,spec,deferred)
        end associate
    end subroutine

    subroutine format(self,s,spec)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(format_spec), intent(out) :: spec
        if (self%items(s)%kind /= stmt_format) return
        associate(v=>self%file%source%index%view)
            call read_format(v,self%items(s)%code+1,v%stmt(s+1),spec)
        end associate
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

    ! Parsing needs no name table. With trees disabled the index retains
    ! only the primary view, even if the file also owns a composed view.
    subroutine parse(self, s, region, tree)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(expression_region), intent(in) :: region
        type(expression_tree), intent(inout) :: tree
        integer :: current, shift

        shift = 0
        if (allocated(self%combined)) call self%translate(s, current, shift)
        associate (r => region%tokens)
            call read_expression(self%context, span(r%first + shift, r%last + shift), tree, &
                                 argument=region%role == role_argument)
        end associate
    end subroutine parse

    integer function expression_scope(self, s) result(scope)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        integer :: current, shift

        current = s
        if (allocated(self%combined)) call self%translate(s, current, shift)
        scope = self%scopes(current)%scope
    end function expression_scope

    ! The tree is read-only after parsing. Bind initializes a parallel
    ! result array; infer refines the entries for this occurrence in place.
    subroutine bind_records(self, s, tree, bindings)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(expression_tree), intent(in) :: tree
        type(reference_binding), allocatable, intent(inout) :: bindings(:)

        if (tree%count == 0) return
        if (allocated(bindings)) then
            if (size(bindings) < tree%count) deallocate(bindings)
        end if
        if (.not. allocated(bindings)) allocate(bindings(max(16, 2 * tree%count)))
        call classify_references(self, s, tree, bindings=bindings(:tree%count))
    end subroutine bind_records

    ! Binding alone needs one integer per node, without declaration links.
    subroutine bind_kinds(self, s, tree, kinds)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(expression_tree), intent(in) :: tree
        integer, allocatable, intent(inout) :: kinds(:)

        if (tree%count == 0) return
        if (allocated(kinds)) then
            if (size(kinds) < tree%count) deallocate(kinds)
        end if
        if (.not. allocated(kinds)) allocate(kinds(max(16, 2 * tree%count)))
        call classify_references(self, s, tree, kinds=kinds(:tree%count))
    end subroutine bind_kinds

    subroutine classify_references(self, s, tree, bindings, kinds)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(expression_tree), intent(in) :: tree
        type(reference_binding), optional, intent(inout) :: bindings(:)
        integer, optional, intent(out) :: kinds(:)
        integer :: scope

        if (.not. self%trees) error stop 'flint_semantics: binding requires trees'
        scope = expression_scope(self, s)
        associate (a => self%aliases)
            if (a%count > 0) then
                call bind_references(self%context, tree, self%scopes, scope, self%names, bindings, &
                                     aliases=a%names(:a%count), kinds=kinds)
            else
                call bind_references(self%context, tree, self%scopes, scope, self%names, bindings, kinds=kinds)
            end if
        end associate
    end subroutine classify_references

    subroutine infer(self, s, region, tree, facts, bindings, resolve_data)
        class(semantic_index), intent(in) :: self
        integer, intent(in) :: s
        type(expression_region), intent(in) :: region
        type(expression_tree), intent(in) :: tree
        type(type_fact), allocatable, intent(inout) :: facts(:)
        type(reference_binding), allocatable, intent(inout) :: bindings(:)
        logical, optional, intent(in) :: resolve_data
        integer :: scope

        if (.not. self%trees .or. .not. self%typed) error stop 'flint_semantics: inference requires trees and types'
        if (tree%root == 0) return
        if (.not. allocated(bindings)) error stop 'flint_semantics: bind before inference'
        if (size(bindings) < tree%count) error stop 'flint_semantics: insufficient bindings for this tree'
        scope = expression_scope(self, s)
        call infer_types(self%context, tree, self%scopes, scope, self%names, facts, self%aliases, &
                         self%lookup, bindings, resolve_data)
        if (region%role /= role_callee .or. .not. associated(self%lookup)) return
        associate (root => tree%nodes(tree%root))
            if (root%kind == name_node) bindings(tree%root)%project_subroutine = &
                self%lookup%specific_procedure(self%context, scope, root%token, 'subroutine')
        end associate
    end subroutine infer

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
        if (.not.self%trees) error stop 'flint_semantics: build with trees enabled'
        if (present(access).neqv.present(selectors)) error stop 'flint_semantics: pass both access and selectors'
        track=present(access)
        if (present(resolve_data)) track=track.or.resolve_data
        if (track.and..not.self%typed) error stop 'flint_semantics: resolving data requires types'
        call self%parse(s, region, tree)
        call self%bind(s, tree, bindings)
        if (.not. self%typed .or. tree%root == 0) return
        call self%infer(s, region, tree, facts, bindings, track)
        if (present(access)) call self%effects(tree, bindings, region%role, access, selectors)
    end subroutine expression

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
        call cursor%writers%connect(uses, s, size(self%context%hash), self%items(s)%kind == stmt_assignment .and. &
            list%coverage=='complete'.and.self%items(s)%code==self%file%source%index%view%stmt(s)+1)
        cursor%previous=current
    end subroutine
end module
