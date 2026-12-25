module analysis_visitors
    use flint_project, only: project_visitor
    use flint_macros, only: macro_visitor
    implicit none
    type, extends(project_visitor) :: references
        integer :: count=0
        character(32) :: name,role,parent
        integer :: line
    contains
        procedure :: accept => reference
    end type
    type, extends(macro_visitor) :: directives
        integer :: count=0
    contains
        procedure :: accept => directive
    end type
contains
    subroutine reference(self,name,role,parent,path,line,level,last)
        class(references), intent(inout) :: self
        character(*), intent(in) :: name,role,parent,path
        integer, intent(in) :: line,level
        logical, intent(in) :: last
        if (index(path,'tests/fixtures/')/=1.or.level>1) error stop 'Unexpected project location'
        self%count=self%count+1
        self%name=name
        self%role=role
        self%parent=parent
        self%line=line
    end subroutine

    subroutine directive(self,name,path,line,op,body)
        class(directives), intent(inout) :: self
        character(*), intent(in) :: name,path,op,body
        integer, intent(in) :: line
        self%count=self%count+1
        if (name=='DEBUG'.and.(op/='ifdef'.or.line/=7)) error stop 'Conditional location'
    end subroutine
end module

program test_analysis
    use flint_statements, only: stmt_assignment
    use flint_semantics, only: reference_node, data_binding, access_label
    use flint_lexical, only: lexical_form, name_rule
    use analysis_visitors, only: references, directives
    use flint_source, only: source_file, metrics, index_file
    use flint_analysis, only: analysis_file, options, document, doc_issue, policy
    use flint_semantics, only: semantic_index, region_list, statement_access, dependency_cursor, concurrent_header
    use flint_semantics, only: expression_tree, type_fact, reference_binding, coindexed_node, image_node
    use flint_semantics, only: span, coshape_spec, format_spec, header_spec
    use flint_semantics, only: fmt_group, fmt_i, fmt_x, fmt_p, fmt_e, fmt_unlimited, fmt_g, fmt_colon, fmt_string
    use flint_semantics, only: statement_form, scope_parts, expression_requirement, array_spec
    use flint_standards, only: language_profile, feature_list, collect_features, catalog
    use flint_project, only: project_index, string, query_calls, visit_ok, visit_missing, visit_error
    use flint_macros, only: macro_index
    use source_edits, only: edit_batch, apply_edits
    use formatting, only: assignment
    implicit none
    type(source_file) :: source
    type(analysis_file), target :: file
    type(semantic_index), target :: idx
    type(lexical_form) :: atom
    type(project_index), target :: project
    type(options) :: config
    type(metrics) :: stats,bulk
    type(document) :: doc
    type(doc_issue), allocatable :: issues(:)
    type(region_list) :: regions
    type(statement_access) :: uses
    type(dependency_cursor) :: cursor
    type(macro_index) :: macros
    type(directives) :: cpp
    type(references) :: hits
    type(string) :: paths(2)
    type(policy) :: style
    type(edit_batch) :: edits
    character, allocatable :: snapshot(:),output(:)
    integer :: i,status
    logical :: ok,blocked

    paths(1)%value='tests/fixtures/geometry.F90'
    paths(2)%value='tests/fixtures/demo.f90'
    config%enabled=.true.
    call source%load(paths(1)%value,ok,config)
    if (.not.ok) error stop 'Source load'
    call source%statistics(stats,extended=.true.)
    call index_file(paths(1)%value,bulk,ok,config,.true.)
    if (.not.ok.or.stats%arguments/=2.or.stats%functions/=1.or.stats%directives/=3) error stop 'Statistics'
    if (bulk%arguments/=stats%arguments.or.bulk%statements/=stats%statements) error stop 'Bulk index'
    call file%load(paths(1)%value,ok,config)
    if (.not.ok) error stop 'Analysis load'
    call file%documentation(doc,ok)
    if (.not.ok) error stop 'Documentation'
    call doc%missing(paths(1)%value,.true.,.true.,issues,i)
    if (i/=4.or.issues(1)%line/=1) error stop 'Missing documentation'
    call idx%build(file)
    if (idx%count() /= 8 .or. idx%items(6)%kind /= stmt_assignment) error stop 'Semantic statements'
    do i=1,6
        call idx%regions(i,regions,access=.true.)
        call idx%dependencies(i,regions,uses,cursor)
    end do
    if (uses%count/=3.or.uses%destination==0.or.uses%unresolved/=0) error stop 'Assignment dependencies'
    if (idx%spelling(uses%items(uses%destination)%token)/='area') error stop 'Destination spelling'
    call idx%lexical(uses%items(uses%destination)%token,atom)
    if (atom%rule/=name_rule.or.atom%body%last/=4) error stop 'Destination lexical form'
    call macros%build(paths,ok,cpp)
    if (.not.ok.or.cpp%count/=2.or.macros%keys%n/=2) error stop 'Macro inventory'
    if (macros%totals(2)%before_set/=1) error stop 'Before-set test'
    call project%visit(query_calls,'demo',1,hits,status)
    if (status/=visit_error.or.hits%count/=0) error stop 'Query before build'
    call project%build(paths(2:),ok)
    if (.not.ok) error stop 'Default project build'
    call project%build(paths,ok,config=config)
    if (.not.ok) error stop 'Configured project build'
    call project%build(paths,config,ok)
    if (.not.ok) error stop 'Project build'
    call project%visit('calls','DEMO',1,hits,status)
    if (status/=visit_ok.or.hits%count/=2.or.hits%name/='geometry::area'.or.hits%line/=5) error stop 'Calls'
    hits%count=0
    call project%visit(query_calls,'DEMO',1,hits,status)
    if (status/=visit_ok.or.hits%count/=2.or.hits%name/='geometry::area') error stop 'Numeric query'
    call project%visit(0,'DEMO',1,hits,status)
    if (status/=visit_error.or.hits%count/=2) error stop 'Invalid query code'
    hits%count=0
    call project%visit('uses','area',1,hits,status)
    if (status/=visit_ok.or.hits%count/=2.or.hits%role/='call'.or.hits%parent/='geometry::area') error stop 'Uses'
    call project%visit('callers','missing',1,hits,status)
    if (status/=visit_missing.or.hits%count/=2) error stop 'Missing definition'

    style%enabled=.false.
    style%enabled(assignment)=.true.
    call spacing('x=1')
    if (blocked.or.edits%count/=2) error stop 'Spacing edits'
    call apply_edits(file%source%text,edits%items(:edits%count),output,ok)
    if (.not.ok.or.size(output)/=5) error stop 'Apply spacing'
    if (transfer(output,'     ')/='x = 1'.or.size(file%source%text)/=3) error stop 'Changed snapshot'
    call spacing('x='//repeat('1',130))
    if (.not.blocked.or.edits%count/=0) error stop 'Line length guard'
    call file%load('tests/fixed/loops.f',ok,config)
    if (.not.ok) error stop 'Fixed load'
    call file%spacing_edits(style,edits,ok,blocked)
    if (ok.or.edits%count/=0) error stop 'Fixed form guard'
    if (doc%units(1)%name/='geometry'.or.doc%notes(2)%line/=5) error stop 'Independent documentation'
    call grammar()
    call designators()
    call coarrays()
    call statement_grammar()
    call expression_stages()
    call association_stages()
    call size_stages()
    call inquiry_stages()
    call procedure_stages()
    call argument_mapping()
contains
    subroutine argument_mapping()
        use flint_semantics, only: arguments_invalid, procedure_interface, intent_out
        type(expression_tree) :: tree
        type(type_fact), allocatable :: facts(:)
        type(reference_binding), allocatable :: bindings(:)
        type(reference_binding) :: callee
        type(procedure_interface), pointer :: sig
        integer, allocatable :: slots(:)
        integer :: base,first,second,inner,i
        call file%load_string('mapping.f90','program demo; integer :: x; '// &
            'print *, f(c=f(2),a=1); if (.true.) call put(c=x,a=2); call put(1,c=x); '// &
            'call put(a=2); call put(2,a=1,c=x); call put(bad=1); call missing(1); call empty; '// &
            'call put(2.,c=x); print *, f(a=1,a=2); contains; '// &
            'integer function f(a,b,c); integer :: a; integer, optional :: b,c; end function; '// &
            'subroutine put(a,b,c); integer :: a; integer, optional :: b; integer, intent(out) :: c; '// &
            'end subroutine; subroutine empty; end subroutine; end',ok,config)
        if (.not.ok) error stop 'Argument mapping input'
        call idx%build(file)
        call idx%regions(3,regions)
        call idx%expression(3,regions%items(1),tree,facts,bindings,dummy_slots=slots)
        base=tree%nodes(tree%root)%child
        first=tree%nodes(base)%next
        second=tree%nodes(first)%next
        inner=tree%nodes(first)%child
        if (slots(first)/=3.or.slots(second)/=1) error stop 'Reordered function arguments'
        if (slots(tree%nodes(tree%nodes(inner)%child)%next)/=1) error stop 'Nested function argument'
        if (count(slots(:tree%count)/=0)/=3) error stop 'Propagated dummy association'
        callee=idx%call_binding(4,slots)
        if (.not.allocated(slots)) error stop 'Missing conditional CALL association'
        if (size(slots)/=2.or.any(slots/=[3,1])) error stop 'Conditional CALL keywords'
        sig=>idx%signature(callee)
        if (sig%dummy(slots(1))%intent/=intent_out) error stop 'CALL dummy identity'
        callee=idx%call_binding(5,slots)
        if (any(slots/=[1,3])) error stop 'Skipped optional argument'
        do i=6,9
            callee=idx%call_binding(i,slots)
            if (allocated(slots)) error stop 'Partial or unavailable association'
        end do
        callee=idx%call_binding(10,slots)
        if (.not.allocated(slots)) error stop 'No-argument CALL'
        if (size(slots)/=0) error stop 'Spurious actual argument'
        callee=idx%call_binding(11,slots)
        if (callee%argument_status/=arguments_invalid) error stop 'Expected independent type error'
        if (any(slots/=[1,3])) error stop 'Type error lost association'
        call idx%regions(12,regions)
        call idx%parse(12,regions%items(1),tree)
        call idx%bind(12,tree,bindings)
        call idx%infer(12,regions%items(1),tree,facts,bindings,dummy_slots=slots)
        if (any(slots(:tree%count)/=0)) error stop 'Malformed function arguments'
    end subroutine

    subroutine procedure_stages()
        use flint_semantics, only: arguments_valid, arguments_invalid, arguments_unchecked, procedure_interface, gfortran_model
        type(expression_tree) :: tree
        type(type_fact), allocatable :: facts(:)
        type(reference_binding), allocatable :: bindings(:)
        type(reference_binding) :: callee
        type(procedure_interface), pointer :: sig
        call file%load_string('specific.f90','program demo; print *,f(2); call put(1.); contains; '// &
            'integer function f(x); real :: x; end function; subroutine put(a); real :: a; end subroutine; end',ok,config)
        if (.not.ok) error stop 'Procedure input'
        call idx%build(file,types=.true.)
        call idx%regions(2,regions)
        call idx%parse(2,regions%items(1),tree)
        call idx%bind(2,tree,bindings)
        if (bindings(tree%root)%argument_status/=arguments_unchecked) error stop 'Premature procedure check'
        call idx%infer(2,regions%items(1),tree,facts,bindings)
        if (bindings(tree%root)%argument_status/=arguments_invalid) error stop 'Wrong actual type'
        if (facts(tree%root)%kind_value/=0) error stop 'Unexpected native processor assumption'
        sig=>idx%signature(bindings(tree%root))
        if (.not.associated(sig)) error stop 'Missing function signature'
        if (size(sig%dummy)/=1.or.sig%names(1)/='x') error stop 'Function dummy'
        callee=idx%call_binding(3)
        if (callee%argument_status/=arguments_valid) error stop 'Subroutine argument'
        sig=>idx%signature(callee)
        if (.not.associated(sig)) error stop 'Missing subroutine signature'
        if (sig%names(1)/='a') error stop 'Subroutine dummy'
        call idx%build(file,types=.true.,processor=gfortran_model)
        call idx%regions(2,regions)
        call idx%expression(2,regions%items(1),tree,facts,bindings)
        if (facts(tree%root)%kind_value/=4) error stop 'Missing configured integer kind'
    end subroutine

    subroutine inquiry_stages()
        use flint_semantics, only: arguments_valid, arguments_invalid, arguments_unknown
        type(expression_tree) :: tree
        type(type_fact), allocatable :: facts(:)
        type(reference_binding), allocatable :: bindings(:)
        integer, parameter :: expected(*)=[arguments_valid,arguments_invalid,arguments_unknown, &
                                          arguments_valid,arguments_valid,arguments_valid]
        integer :: i,root
        call file%load_string('inquiry.f90','subroutine inspect(x); type(real(8)),optional::x; '// &
            'real,pointer::p; print *,present(x),allocated(x),associated(p),kind(x),rank(x),shape(1,kind=kind(1)); '// &
            'end',ok,config)
        if (.not.ok) error stop 'Inquiry input'
        call idx%build(file,types=.true.)
        call idx%regions(4,regions)
        if (regions%count/=size(expected)) error stop 'Inquiry output count'
        do i=1,regions%count
            call idx%expression(4,regions%items(i),tree,facts,bindings)
            root=tree%root
            if (root==0) error stop 'Inquiry parse'
            if (bindings(root)%argument_status/=expected(i)) error stop 'Inquiry argument status'
            if (facts(root)%rank/=merge(1,0,i==6)) error stop 'Inquiry result rank'
        end do
        if (count(bindings(:tree%count)%argument_status==arguments_valid)/=2) error stop 'Nested kind inquiry'
    end subroutine

    subroutine size_stages()
        use flint_semantics, only: arguments_unchecked, arguments_valid, arguments_invalid, arguments_unknown, &
                                   argument_reason_label
        type(expression_tree) :: tree
        type(type_fact), allocatable :: facts(:)
        type(reference_binding), allocatable :: bindings(:)
        integer, parameter :: expected(*) = [arguments_invalid, arguments_unknown, arguments_valid, arguments_unchecked]
        integer :: s, root
        call file%load_string('size.f90', 'program p; integer a(2),i; print *,size(a,2); print *,size(a,i); '// &
                              'print *,size(a); print *,size(a)+1; end', ok, config)
        if (.not.ok) error stop 'SIZE input'
        call idx%build(file, types=.true.)
        do s=3,6
            call idx%regions(s, regions)
            call idx%parse(s, regions%items(1), tree)
            root=tree%root
            call idx%bind(s, tree, bindings)
            if (bindings(root)%argument_status/=arguments_unchecked) error stop 'Premature SIZE validation'
            call idx%infer(s, regions%items(1), tree, facts, bindings)
            if (bindings(root)%argument_status/=expected(s-2)) error stop 'SIZE argument status'
            if (facts(root)%rank/=0) error stop 'Lost scalar result'
            if (s==3.and.argument_reason_label(bindings(root)%argument_reason)/='dim_range') error stop 'DIM reason'
            if (s==6.and.count(bindings(:tree%count)%argument_status==arguments_valid)/=1) error stop 'Nested SIZE'
        end do
    end subroutine

    subroutine association_stages()
        ! Cross the initial allocation boundary, then use the last alias
        ! as the selector in a nested header.
        character(*), parameter :: code = 'program p; real a(2); '// &
            'associate(b=>a,c=>a,d=>a,e=>a,f=>a,g=>a,h=>a,j=>a,k=>a); '// &
            'associate(v=>k); print *,v(1); end associate; print *,v(1); end associate; end'
        type(expression_tree) :: tree
        type(type_fact), allocatable :: facts(:)
        type(reference_binding), allocatable :: bindings(:)
        integer :: mode, s

        call file%load_string('aliases.f90', code, ok, config)
        if (.not. ok) error stop 'Association input'
        do mode = 1, 2
            call idx%build(file, types=mode == 2)
            do s = 5, 7, 2
                call idx%regions(s, regions)
                if (regions%count /= 1) error stop 'Alias output region'
                call idx%parse(s, regions%items(1), tree)
                if (tree%root == 0) error stop 'Alias reference syntax'
                call idx%bind(s, tree, bindings)
                if (s == 7) then
                    if (bindings(tree%root)%kind == data_binding) error stop 'Alias escaped its scope'
                    cycle
                end if
                if (bindings(tree%root)%kind /= data_binding) error stop 'Missing nested alias'
                if (mode == 1) cycle
                call idx%infer(s, regions%items(1), tree, facts, bindings)
                if (facts(tree%root)%rank /= 0) error stop 'Nested selector lost its shape'
            end do
        end do
    end subroutine association_stages

    subroutine expression_stages()
        type(expression_tree) :: tree
        type(type_fact), allocatable :: facts(:)
        type(reference_binding), allocatable :: bindings(:)
        integer :: root

        call file%load_string('stages.f90', 'program p; integer i, a(4); a(i) = 2; end', ok)
        if (.not. ok) error stop 'Stage input'
        call idx%build(file, trees=.false.)
        call idx%regions(3, regions, access=.true.)
        if (regions%count /= 2) error stop 'Assignment regions'
        call idx%parse(3, regions%items(1), tree)
        root = tree%root
        if (root == 0) error stop 'Parse without names'
        if (tree%nodes(root)%kind /= reference_node) error stop 'Expected reference syntax'

        call idx%build(file, types=.false.)
        call idx%regions(3, regions, access=.true.)
        call idx%expression(3, regions%items(1), tree, facts, bindings)
        if (bindings(tree%root)%kind /= data_binding) error stop 'Binding without inference'
        if (allocated(facts)) error stop 'Untyped pass allocated facts'

        call idx%build(file)
        call idx%regions(3, regions, access=.true.)
        call idx%parse(3, regions%items(1), tree)
        call check_read_only_tree(tree)
    end subroutine expression_stages

    ! INTENT(IN) makes mutating the parsed tree a compile-time error.
    subroutine check_read_only_tree(tree)
        type(expression_tree), intent(in) :: tree
        type(type_fact), allocatable :: facts(:)
        type(reference_binding), allocatable :: bindings(:), second(:)
        integer, allocatable :: kinds(:)
        integer, allocatable :: access(:)
        logical, allocatable :: selectors(:)
        integer :: root, base, subscript

        associate (lhs => regions%items(1))
            root = tree%root
            call idx%bind(3, tree, bindings)
            if (bindings(root)%kind /= data_binding) error stop 'Missing local binding'
            call idx%bind(3, tree, kinds)
            if (any(kinds(:tree%count) /= bindings(:tree%count)%kind)) error stop 'Inconsistent compact bindings'
            call idx%infer(3, lhs, tree, facts, bindings, resolve_data=.true.)
            if (facts(root)%rank /= 0) error stop 'Expected scalar element'
            base = tree%nodes(root)%child
            subscript = tree%nodes(base)%next
            ! The reference owns the declaration link; the name carries the write.
            if (bindings(root)%declaration_token == 0) error stop 'Missing array declaration'
            call idx%effects(tree, bindings, lhs%role, access, selectors)
            if (access_label(access(base)) /= 'write') error stop 'Array write'
            if (access_label(access(subscript)) /= 'read' .or. .not. selectors(subscript)) error stop 'Subscript read'
            call idx%bind(3, tree, second)
            if (second(root)%declaration_token /= 0) error stop 'Unexpected declaration at bind time'
            if (bindings(root)%declaration_token == 0) error stop 'Lost independent result'
            call idx%bind(3, tree, bindings)
            if (any(bindings(:tree%count)%declaration_token /= 0)) error stop 'Stale links after rebinding'
            call idx%infer(3, lhs, tree, facts, bindings)
            if (bindings(root)%kind /= data_binding) error stop 'Lost binding after reuse'
        end associate
    end subroutine check_read_only_tree

    subroutine statement_grammar()
        type(format_spec) :: fmt
        type(header_spec) :: h
        type(statement_form) :: form
        type(scope_parts) :: layout
        type(expression_requirement) :: expected
        type(array_spec) :: dims
        character, parameter :: nl=new_line(' ')
        character(*), parameter :: text='real(kind=wp) function foo(x) result(y) bind(c,name="foo")'//nl// &
            'data ((a(i,j), integer(kind=8) :: i=1,n),j=1,m) / 6*0 /'//nl// &
            '10 format(2(I4,1x),-1PE12.3E2,*(g0,:,","))'//nl//'end function'
        snapshot=transfer(text,[' '])
        call file%load('grammar.f90',ok,config,snapshot=snapshot)
        if (.not.ok) error stop 'Grammar input'
        call idx%build(file,trees=.false.)
        call idx%header(1,h)
        if (.not.h%complete.or.h%rule/=1533.or.h%binding%first==0) error stop 'Function header'
        if (idx%spelling(h%result_name)/='y') error stop 'Function result'
        if (h%result_type%first /= h%prefix%first .or. h%result_type%last /= h%prefix%last) &
            error stop 'Function result type'
        if (h%bind_name%first /= h%binding%first+6 .or. h%bind_name%last /= h%binding%last-1) &
            error stop 'Binding name expression'
        call idx%regions(2,regions)
        if (regions%nloops/=2.or..not.regions%complete()) error stop 'Nested DATA loops'
        if (.not.regions%complete()) error stop 'Region coverage inquiry'
        if (regions%items(2)%data_set/=1.or.regions%items(2)%implied_index/=regions%loops(2)%variable) &
            error stop 'Nested DATA kind selector'
        if (regions%loops(2)%parent/=regions%loops(1)%variable) error stop 'Nested loop parent'
        if (regions%loops(2)%integer_spec%first==0) error stop 'Missing index spec'
        call idx%format(3,fmt)
        if (.not.fmt%complete.or.fmt%count/=9) error stop 'FORMAT tree'
        if (any(fmt%items(:9)%code/=[fmt_group,fmt_i,fmt_x,fmt_p,fmt_e,fmt_unlimited,fmt_g,fmt_colon,fmt_string])) &
            error stop 'FORMAT descriptor codes'
        if (fmt%items(2)%parent/=1.or.fmt%items(7)%parent/=6) error stop 'FORMAT parent'
        associate(r=>fmt%items(5)%width)
            if (fmt%text(r%first:r%last)/='12') error stop 'Split FORMAT descriptor'
        end associate
        call idx%format(4,fmt)
        if (fmt%complete.or.allocated(fmt%items)) error stop 'Stale FORMAT'
        call idx%form(1,form)
        if (form%parts(1)%rule/=1529.or.form%link%closing/=4) error stop 'Function prefix'
        call idx%parts(1,layout)
        if (.not.layout%complete.or.layout%specification%last/=3) error stop 'Specification part'
        call idx%requirement(2,regions%items(1),expected)
        if (.not.expected%variable) error stop 'DATA object requirement'
        snapshot=transfer('integer, allocatable :: a(:,:)'//nl//'end',[' '])
        call file%load('grammar.f90',ok,config,snapshot=snapshot)
        if (.not.ok) error stop 'Array grammar input'
        call idx%build(file,trees=.false.)
        call idx%shape(1,1,dims)
        if (.not.dims%complete.or.dims%rule/=822) error stop 'Deferred shape'
        if (size(dims%dims)/=2.or.any(dims%dims%colon==0)) error stop 'Dimension tokens'
        call idx%shape(2,1,dims)
        if (dims%complete.or.allocated(dims%dims)) error stop 'Stale dimensions'
    end subroutine

    subroutine coarrays()
        type(coshape_spec) :: c
        type(span) :: shape
        integer :: t,first
        character, parameter :: nl=new_line(' ')
        character(*), parameter :: text='real, codimension[0:max(1,n),lo:*] :: a(5),b'//nl// &
            'integer, allocatable :: q(:)[:,:],r'//nl//'allocate(q(n)[0:k,*])'//nl//'sync images(*)'
        snapshot=transfer(text,[' '])
        call file%load('coshape.f90',ok,config,snapshot=snapshot)
        if (.not.ok) error stop 'Coshape source'
        call idx%build(file,trees=.false.)
        call idx%declarator(1,1,t,shape,coshape=c)
        if (.not.c%complete.or.c%corank/=2.or.c%deferred.or.shape%first==0) error stop 'Shared coshape'
        if (idx%spelling(c%bounds(1)%upper%first)/='max'.or.idx%spelling(c%bounds(2)%lower%first)/='lo') &
            error stop 'Coshape limits'
        first=c%tokens%first
        call idx%declarator(1,2,t,shape,coshape=c)
        if (c%tokens%first/=first.or.shape%first/=0) error stop 'Scalar coarray'
        call idx%declarator(2,1,t,shape,coshape=c)
        if (.not.c%deferred.or.c%corank/=2.or.c%bounds(2)%colon==0) error stop 'Deferred coshape'
        call idx%declarator(2,2,t,shape,coshape=c)
        if (c%tokens%first/=0.or.allocated(c%bounds)) error stop 'Stale coshape'
        call idx%regions(3,regions)
        if (regions%ncoshapes/=1.or.regions%image_control==0) error stop 'Allocation coshape'
        if (regions%coshapes(1)%bounds(2)%star==0.or.regions%count/=4) error stop 'Allocation cobounds'
        call idx%regions(4,regions)
        if (regions%ncoshapes/=0.or.regions%all_images==0.or.regions%count/=0) error stop 'All images'
    end subroutine

    subroutine designators()
        type(expression_tree) :: tree
        type(type_fact), allocatable :: facts(:)
        type(reference_binding), allocatable :: bindings(:)
        integer :: base,image,cosub,spec
        snapshot=transfer('x=a(@lo:hi)[p,team_number=team]', [' '])
        call file%load('designators.f90',ok,config,snapshot=snapshot)
        if (.not.ok) error stop 'Designator source'
        call idx%build(file)
        call idx%regions(1,regions)
        call idx%expression(1,regions%items(1),tree,facts,bindings)
        if (tree%root==0) error stop 'Coindexed designator'
        if (tree%nodes(tree%root)%kind/=coindexed_node) error stop 'Coindexed root'
        base=tree%nodes(tree%root)%child
        image=tree%nodes(base)%next
        if (tree%nodes(image)%kind/=image_node.or.tree%nodes(image)%rule()/=926) error stop 'Selector'
        if (idx%spelling(tree%nodes(image)%first)/='['.or.idx%spelling(tree%nodes(image)%last)/=']') error stop 'Brackets'
        cosub=tree%nodes(image)%child
        spec=tree%nodes(cosub)%next
        if (idx%spelling(tree%nodes(cosub)%token)/='p'.or.tree%nodes(spec)%rule()/=928) error stop 'Image arguments'
        if (tree%nodes(tree%nodes(tree%nodes(base)%child)%next)%rule()/=923) error stop 'Multiple triplet'
    end subroutine

    subroutine grammar()
        type(concurrent_header) :: h
        type(language_profile) :: profile
        type(feature_list) :: features
        character, parameter :: nl=new_line(' ')
        character(*), parameter :: text='program p'//nl// &
            'outer: do concurrent(integer(kind=4) :: i=1:size(a,1):2, j=max(1,2):n, a(i)>j) &'//nl// &
            ' local(x,y) local_init(z) shared(a) default(none) reduce(+:total) reduce(.and.:ok)'//nl// &
            'end do outer'//nl//'forall(integer=1:n) a(integer)=1'//nl//'end'//nl
        integer :: id
        snapshot=transfer(text,[' '])
        call file%load('grammar.f90',ok,config,snapshot=snapshot)
        if (.not.ok) error stop 'Grammar source'
        call idx%build(file)
        call idx%concurrent(2,h)
        if (.not.h%complete) error stop 'Concurrent header'
        if (size(h%controls)/=2.or.size(h%locality)/=6) error stop 'Concurrent lists'
        if (idx%spelling(h%kind_expr%first)/='4'.or.idx%spelling(h%controls(1)%step%first)/='2') error stop 'Control'
        if (idx%spelling(h%controls(2)%name)/='j'.or.h%controls(2)%step%first/=0) error stop 'Second index'
        if (idx%spelling(h%mask%last)/='j'.or.idx%spelling(h%locality(1)%names%last)/='y') error stop 'Mask/locality'
        if (idx%spelling(h%locality(6)%operation)/='.and.'.or.h%locality(4)%names%first/=0) error stop 'Reduction'
        call collect_features(idx,2,features)
        if (features%count/=7) error stop 'Concurrent features'
        id=features%items(6)%id
        if (catalog(id)%name/='reduce-locality') error stop 'Feature name'
        call profile%select_standard('f2018',ok)
        if (.not.ok.or.profile%permits(id)) error stop 'F2018 reduction'
        call profile%set_feature('reduce-locality',.true.,ok)
        if (.not.ok.or..not.profile%permits(id).or.profile%status(id)/='not-introduced') error stop 'Feature override'
        call idx%concurrent(4,h)
        if (.not.h%complete.or.h%integer_spec%first/=0) error stop 'Index named integer'
        call idx%concurrent(3,h)
        if (h%complete.or.h%tokens%first/=0.or.allocated(h%controls)) error stop 'Stale header'
    end subroutine

    subroutine spacing(text)
        character(*), intent(in) :: text
        snapshot=transfer(text,[' '])
        call file%load('memory.f90',ok,config,snapshot=snapshot)
        if (.not.ok.or.allocated(snapshot)) error stop 'Snapshot ownership'
        call file%spacing_edits(style,edits,ok,blocked)
        if (.not.ok) error stop 'Spacing analysis'
    end subroutine
end program
