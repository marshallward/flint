! Exercise the analysis archive without the CLI, renderer or formatter.
program test_frontend
    use frontend, only: analysis_request, source_file, analyze_file, analyze_buffer, index_buffer, source_index
    use preprocessing, only: options, macro_table, header_cache
    use expansion, only: occurrence_set
    use expression_regions, only: region_list, collect_regions
    use flint_roles, only: role_count, role_label, role_lhs, role_rhs, role_input, role_output
    use expression_access, only: root_access, access_label, write_value
    use expressions, only: expression_tree, read_expression, multiply, literal_node, parse_complete
    use expression_types, only: association_table, collect_associations, type_fact, infer_types, floating, whole
    use project, only: project_file, unit_model, project_unit, summarize, collect_project, names, sort_names, file_bindings
    use project, only: linked_type, project_lookup
    use project, only: site_call, site_designator, site_operand, site_import, site_extends, site_type, site_dispatch
    use symbols, only: boolean, unknown
    use bulk_scanner, only: inactive_bit, matches_key
    use syntax, only: statement, classify
    use declarations, only: span, declared_names, attr_dimension, attr_codimension, attr_target, attr_save, attr_public
    use symbols, only: declared_entity, declaration_facts, facts_for, derived
    use symbols, only: entity_ref, local_names, data_binding, procedure_binding, intrinsic_binding, indirect_binding, &
                        ambiguous_binding, type_binding, real_type, binding_map, binding_result, &
                        projected, uncovered, unresolved, conflicting, nonprojectable, unbound
    use flint_statements, only: stmt_declaration, stmt_program
    implicit none
    type(source_file) :: source
    type(options) :: config
    type(analysis_request) :: request
    character(*), parameter :: path='tests/fixtures/geometry.F90'
    logical :: ok
    integer :: t,active

    config%enabled=.true.
    request%semantic=.true.
    call analyze_file(path,config,request,source,ok)
    if (.not.ok) error stop 'Configured analysis failed'
    associate(idx=>source%index, view=>source%index%view)
        if (allocated(idx%units)) error stop 'Unexpected physical unit table'
        if (size(view%units)/=2) error stop 'Expected module and function'
        if (.not.any(idx%kinds(:idx%lexemes)>=inactive_bit)) error stop 'Missing inactive branch'
        if (view%count/=1) error stop 'Expected one invocation'
        t=view%expansions(1)%first
        if (.not.matches_key(view%text,view%lo(t),view%hi(t),'2')) error stop 'Wrong expansion'
        if (.not.matches_key(source%text,view%source_lo(t),view%source_hi(t),'scale')) error stop 'Lost invocation'
        call check_regions()
        active=idx%statements
    end associate

    ! Reusing the result for a raw scan must discard the earlier view.
    config%enabled=.false.
    request=analysis_request(physical_units=.true.)
    call analyze_file(path,config,request,source,ok)
    if (.not.ok) error stop 'Raw analysis failed'
    if (allocated(source%index%view%text).or.source%history%used/=0) error stop 'Stale semantic state'
    if (size(source%index%units)/=2) error stop 'Missing physical units'
    if (source%index%statements/=active+1) error stop 'Expected both branches'
    call check_references()
    call check_roles()
    call check_declaration_facts()
    call check_declaration_parts()
    call check_action_parts()
    call check_associations()
    call check_project()
    call check_linked_types()
    call check_headers()
    call check_scopes()
    call check_imports()
    call check_bindings()
    call check_membership()
    call check_snapshot()
    call check_refresh()
    call check_projection()
    call check_edges()
    call check_site_forms()
    call check_resolution()
    call check_export_cache()
    call check_expression_results()
    call check_paste()
    call check_header_readers()
    call check_intrinsic_catalog()
    call check_intrinsic_arguments()
contains
    subroutine check_resolution()
        use project_resolution, only: lookup_cache, resolve
        type(project_file), target :: files(2)
        type(project_unit), allocatable :: units(:)
        type(unit_model), target :: external
        type(lookup_cache), allocatable :: cache
        type(binding_result) :: answer
        character(:), allocatable :: origin, remote
        logical :: incomplete

        call summarize_buffer('subroutine run; real score; end', files(1))
        call summarize_buffer('real function score(); end; subroutine max(); end', files(2))
        call collect_project(files, external, units, ok, bindings_only=.true., saved_cache=cache)
        if (.not.ok) error stop 'Resolution fixture'
        answer = resolve(units, cache, 2, 'score', site_operand, origin, remote)
        if (answer%kind /= data_binding) error stop 'Scalar treated as a call'
        answer = resolve(units, cache, 2, 'score', site_designator, origin, remote)
        if (answer%kind /= procedure_binding .or. answer%owner /= 3) error stop 'Typed external lookup'
        answer = resolve(units, cache, 2, 'max', site_operand, origin, remote)
        if (answer%kind /= unbound) error stop 'Global fallback for a lexical name'
        answer = resolve(units, cache, 2, 'max', site_designator, origin, remote)
        if (answer%kind /= intrinsic_binding) error stop 'Subroutine hid intrinsic function'
        answer = resolve(units, cache, 2, 'max', site_call, origin, remote)
        if (answer%kind /= procedure_binding .or. answer%owner /= 4) error stop 'External CALL lookup'

        call summarize_buffer('subroutine run; use api; end', files(1))
        call summarize_buffer('module api; end module; module api; end module', files(2))
        call collect_project(files, external, units, ok, bindings_only=.true., saved_cache=cache)
        if (.not.ok) error stop 'Duplicate provider prevented unrelated queries'
        answer = resolve(units, cache, 2, 'x', site_operand, origin, remote, incomplete=incomplete)
        if (answer%kind /= ambiguous_binding .or. incomplete) error stop 'Duplicate provider treated as missing'
        call collect_project(files(:1), external, units, ok, bindings_only=.true., saved_cache=cache)
        if (.not.ok) error stop 'Missing provider prevented unrelated queries'
        answer = resolve(units, cache, 2, 'x', site_operand, origin, remote, incomplete=incomplete)
        if (answer%kind /= unbound .or. .not.incomplete) error stop 'Missing wildcard provider lost'
    end subroutine

    subroutine check_export_cache()
        use binding_maps, only: opaque_binding
        use project_resolution, only: lookup_cache, resolve
        type(project_file), target :: files(1)
        type(project_unit), allocatable :: units(:)
        type(unit_model), target :: external
        type(lookup_cache), allocatable :: cache
        type(binding_result) :: answer
        character(:), allocatable :: origin, remote, code
        character(8) :: key
        logical :: incomplete
        integer :: i, pass

        code = 'module api; use missing, only: alias=>original; integer known; end module; '// &
               'subroutine run; use api; call alias;'
        do i=1,600
            write(key,'(a,i4.4)') 'miss', i
            code = code//'call '//key//';'
        end do
        call summarize_buffer(code//'end; subroutine again; use api; call alias; end', files(1))
        call collect_project(files, external, units, ok)
        if (.not.ok) error stop 'Navigation cache fixture'
        if (size(units(4)%calls) /= 1) error stop 'Lost cached CALL'
        associate(edge => units(4)%calls(1))
            if (edge%origin /= 'missing' .or. edge%remote /= 'original') error stop 'Lost re-export provenance'
        end associate

        ! Typed inquiries preserve an opaque binding for this alias.
        ! Only the call graph carries the remote spelling to its consumer.
        call collect_project(files, external, units, ok, bindings_only=.true., saved_cache=cache)
        if (.not.ok) error stop 'Cache fixture'
        do pass=1,2
            answer = resolve(units, cache, 3, 'alias', site_operand, origin, remote)
            if (answer%kind /= opaque_binding) error stop 'Lost opaque re-export'
            answer = resolve(units, cache, 3, 'known', site_operand, origin, remote)
            if (answer%kind /= data_binding .or. answer%owner /= 2) error stop 'Lost module object'
            ! Force multiple growths, then revisit both hits and misses.
            do i=1,600
                write(key,'(a,i4.4)') 'miss', i
                answer = resolve(units, cache, 3, key, site_operand, origin, remote, incomplete=incomplete)
                if (answer%kind /= unbound .or. incomplete) error stop 'Cached miss changed identity'
            end do
        end do
    end subroutine

    subroutine check_expression_results()
        use expression_results, only: include_rank, complex_result, binary_result
        use flint_semantics, only: kind_default, kind_explicit, kind_unknown, expression_requirement, &
            require_character, require_scalar, require_scalar_or_vector
        use type_facts, only: same_kind
        use symbols, only: string_type
        type(type_fact) :: a, b, f
        type(expression_requirement) :: expected
        integer :: rank
        logical :: conflict

        rank = 0
        call include_rank(rank, -1, conflict)
        if (rank /= -1 .or. conflict) error stop 'Unknown rank treated as scalar'
        call include_rank(rank, 2, conflict)
        if (rank /= 2 .or. conflict) error stop 'Array rank lost'
        call include_rank(rank, 0, conflict)
        if (rank /= 2 .or. conflict) error stop 'Scalar expansion'
        call include_rank(rank, 1, conflict)
        if (.not.conflict) error stop 'Expected rank conflict'
        a = type_fact(floating, 0)
        b = type_fact(floating, 0)
        call a%set_selector('wp',3)
        call b%set_selector('wp',4)
        f = complex_result(a,b)
        if (f%kind_form /= kind_unknown) error stop 'Same spelling overrode different kind origins'
        b = type_fact(whole, 2)
        call b%set_kind(kind_default)
        f = binary_result(multiply,a,b)
        if (f%category /= floating .or. f%rank /= 2 .or. f%kind /= 'wp' .or. f%kind_owner /= 3) &
            error stop 'Mixed numeric result lost symbolic kind or rank'
        if (f%kind_form /= kind_explicit) error stop 'Lost kind form'

        expected = expression_requirement(1206,require_character,require_scalar,default_kind=.true.)
        a = type_fact(string_type, 0)
        call a%set_kind(kind_default)
        b = a
        call b%set_selector('default',0)
        if (same_kind(a,b)) error stop 'Identifier DEFAULT treated as default kind'
        if (expected%compare(a)/='agrees'.or.expected%compare(b)/='unknown') error stop 'Kind requirement'
        expected%rank = require_scalar_or_vector
        a%rank = 2
        if (expected%compare(a)/='conflict') error stop 'Rank requirement'
    end subroutine

    subroutine check_intrinsic_catalog()
        use intrinsic_catalog, only: intrinsic_name, intrinsic_id, procedures, modeled_count, forms, &
                                     no_rule, generic_subroutine, environment_procedure, c_procedure
        integer :: i,id

        do i=1,size(procedures)
            associate(entry=>procedures(i))
                id=intrinsic_id(trim(entry%name))
                if (id/=i.or..not.intrinsic_name(entry%name)) error stop 'Catalog order or duplicate'
                id=intrinsic_id(entry%name,modeled_only=.true.)
                if (i<=modeled_count) then
                    if (id/=i.or.entry%rule==no_rule) error stop 'Missing modeled procedure'
                    if (entry%form<1.or.entry%form>size(forms)) error stop 'Missing argument form'
                else
                    if (id/=0.or.entry%rule/=no_rule.or.entry%form/=0) error stop 'Unexpected modeled procedure'
                end if
            end associate
        end do
        if (intrinsic_name('selected_real_kind_more').or.intrinsic_name('')) error stop 'Partial catalog match'
        if (procedures(intrinsic_id('get_environment_variable'))%family/=generic_subroutine) &
            error stop 'Long procedure name'
        if (procedures(intrinsic_id('compiler_version'))%family/=environment_procedure.or. &
            procedures(intrinsic_id('c_sizeof'))%family/=c_procedure) error stop 'Lost module provider'
    end subroutine

    subroutine check_intrinsic_arguments()
        use declarations, only: spelling
        use intrinsic_catalog, only: intrinsic_id, procedures, forms, argument_form
        use intrinsic_arguments, only: argument_map, match_arguments, matched, missing_argument, extra_argument, &
            unknown_keyword, duplicate_argument, positional_after_keyword, section_argument
        use expressions, only: name_node, literal_node
        character(*), parameter :: code='program p; x=size(kind=4,array=a); x=size(dim=1); x=size(a,1,4,4); '// &
            'x=size(a,fake=1); x=size(a,array=b); x=size(array=a,1); x=size(a,:); x=allocated(scalar=s); '// &
            'x=num_images(team_number=t); x=max(a2=y,a1=x,a999999999999999=z); x=max(1,2,a2=3); '// &
            'x=min(a1=1,a3=2); x=min(1,2,a3=3,a3=4); x=max(1,a01=2); x=size(a,1,4,y); end'
        integer, parameter :: expected(*)=[matched,missing_argument,extra_argument,unknown_keyword, &
            duplicate_argument,positional_after_keyword,section_argument,matched,matched,matched, &
            duplicate_argument,missing_argument,duplicate_argument,unknown_keyword,matched]
        type(source_file) :: file
        type(statement), allocatable :: st(:)
        type(region_list) :: regions
        type(expression_tree) :: tree
        type(argument_map) :: args
        type(argument_form) :: form
        integer :: s,base,id

        file%text=transfer(code,[' '])
        call analyze_buffer('memory',options(),analysis_request(semantic=.true.),file,ok)
        if (.not.ok) error stop 'Argument input failed'
        associate(v=>file%index%view)
            call classify(v%text,v%lo,v%hi,v%hash,v%stmt,v%units,st)
            do s=2,size(expected)+1
                call collect_regions(v,s,st(s),regions)
                if (regions%count/=1) error stop 'Missing argument fixture'
                call read_expression(v,regions%items(1)%tokens,tree)
                if (tree%root==0) error stop 'Missing argument tree'
                base=tree%nodes(tree%root)%child
                id=intrinsic_id(spelling(v%text,v%lo,v%hi,tree%nodes(base)%token))
                if (id==0) error stop 'Unknown argument fixture'
                form=forms(procedures(id)%form)
                ! Exercise a fourth slot without adding a new language rule.
                if (s==size(expected)+1) form%dummy(4)='fourth'
                call match_arguments(form,v,tree,base,args)
                if (args%status/=expected(s-1)) error stop 'Wrong argument association status'
                if (s==2) then
                    if (args%value(2)/=0.or..not.all(args%by_name([1,3]))) error stop 'Lost optional position'
                    if (tree%nodes(args%value(1))%kind/=name_node.or.tree%nodes(args%value(3))%kind/=literal_node) &
                        error stop 'Keyword wrapper in actual values'
                end if
                if (s==size(expected)+1) then
                    if (args%value(4)==0.or.any(args%by_name)) error stop 'Stale keyword state'
                end if
            end do
        end associate
    end subroutine

    subroutine check_header_readers()
        use header_syntax, only: header_spec, read_header
        use statement_forms, only: statement_form, read_form
        character(*), parameter :: code = 'pure real function f(n); integer :: n; 10 format(i3); '// &
            'g(x)=x+1; f=g(n); h(x)=x-1; end function'
        type(source_file) :: file
        type(statement), allocatable :: st(:)
        type(statement_form) :: form
        type(header_spec) :: header

        file%text = transfer(code,[' '])
        call analyze_buffer('memory',options(),analysis_request(semantic=.true.),file,ok)
        if (.not.ok) error stop 'Header input failed'
        associate(v => file%index%view)
            call classify(v%text,v%lo,v%hi,v%hash,v%stmt,v%units,st)
            call read_header(v,st,1,header)
            call read_form(v,st,1,form)
            if (.not.header%complete.or.header%rule/=1533) error stop 'Direct function header'
            if (.not.form%complete.or.form%rule/=header%rule.or.form%count/=1) error stop 'Direct function form'
            if (form%parts(1)%tokens%first/=header%prefix%first.or. &
                form%parts(1)%tokens%last/=header%prefix%last) error stop 'Prefix disagreement'
            if (any(st(1:3)%may_execute).or..not.st(5)%may_execute) error stop 'Execution boundary'
            ! Presentation markers cannot determine whether an assignment is a statement function.
            st(:)%tag = ' '
            call read_header(v,st,4,header)
            if (.not.header%candidate.or.header%arguments%last/=st(4)%code+3.or. &
                header%body%first/=st(4)%code+5) error stop 'Statement function spans'
            call read_header(v,st,6,header)
            if (header%candidate.or.header%rule/=0) error stop 'Statement function after executable assignment'
        end associate
    end subroutine

    subroutine check_action_parts()
        use statement_forms, only: statement_form, read_form
        use flint_roles, only: role_argument, role_callee, role_allocate, role_stat
        character(*), parameter :: code = 'subroutine run; call pool(i)%work(x=f(1,2),*10); '// &
            'allocate(pool(i)%a(0:n),stat=s); 10 continue; end'
        type(source_file) :: file
        type(statement), allocatable :: st(:)
        type(statement_form) :: form
        type(region_list) :: regions
        file%text = transfer(code,[' '])
        call analyze_buffer('memory',options(),analysis_request(semantic=.true.),file,ok)
        if (.not. ok) error stop 'Action input failed'
        associate (v => file%index%view)
            call classify(v%text,v%lo,v%hi,v%hash,v%stmt,v%units,st)
            call read_form(v,st,2,form)
            call collect_regions(v,2,st(2),regions,access=.true.)
            if (.not. form%complete .or. form%count /= 4 .or. regions%count /= 2) error stop 'CALL parts'
            if (any(regions%items(:2)%role /= [role_callee,role_argument])) error stop 'CALL roles'
            if (form%parts(1)%value%first /= form%parts(1)%tokens%last) error stop 'Lost dispatch name'
            if (form%parts(2)%value%first /= regions%items(2)%tokens%first .or. &
                form%parts(2)%value%last /= regions%items(2)%tokens%last) error stop 'Keyword actual span'
            call read_form(v,st,3,form)
            call collect_regions(v,3,st(3),regions)
            if (.not. form%complete .or. form%count /= 4 .or. regions%count /= 4) error stop 'ALLOCATE parts'
            if (regions%items(1)%role /= role_allocate .or. regions%items(4)%role /= role_stat) error stop 'ALLOCATE roles'
            if (form%parts(1)%value%last /= regions%items(1)%tokens%last .or. &
                form%parts(2)%tokens%first /= regions%items(2)%tokens%first) error stop 'Receiver versus bounds'
        end associate
    end subroutine

    subroutine check_paste()
        character(*), parameter :: code='#define CAT(a,b) a ## b'//new_line(' ')//'integer :: CAT(my,Var)'
        type(source_file) :: file
        type(occurrence_set) :: hits
        integer :: k,left
        file%text=transfer(code,[' '])
        call analyze_buffer('memory',options(enabled=.true.,cpp_mode='paste'),analysis_request(semantic=.true.),file,ok)
        if (.not.ok) error stop 'Paste failed'
        associate(v=>file%index%view)
            k=v%expansions(1)%first
            if (.not.matches_key(v%text,v%lo(k),v%hi(k),'myvar')) error stop 'Wrong pasted name'
            left=index(code,'CAT(my')-1
            if (v%source_lo(k)/=left.or.v%source_hi(k)/=len(code)) error stop 'Lost paste site'
            call v%occurrences(1,left+4,left+6,hits)
            if (.not.hits%opaque.or..not.hits%expanded) error stop 'Unprotected paste argument'
            if (allocated(hits%tokens)) then
                if (size(hits%tokens)/=0) error stop 'Generated name attributed to one argument'
            end if
        end associate
    end subroutine

    subroutine check_declaration_facts()
        character(*), parameter :: code='subroutine demo(arg); integer, parameter :: wp=8; '// &
            'real(kind=wp), dimension(3) :: a, b(max(1,2),2); real :: arg(..); '// &
            'real(kind=kind(1.0)) :: c; type(box) :: obj; '// &
            'real :: grid([2,3]), bad(:,3); dimension field(0:2,4); real :: field; end'
        type(source_file) :: file
        type(statement), allocatable :: st(:)
        type(entity_ref) :: a,b
        type(declaration_facts) :: x,y
        type(local_names) :: local
        integer :: k
        file%text=transfer(code,[' '])
        call analyze_buffer('memory',options(),analysis_request(semantic=.true.),file,ok)
        if (.not.ok) error stop 'Declaration input failed'
        associate(v=>file%index%view)
            call classify(v%text,v%lo,v%hi,v%hash,v%stmt,v%units,st)
            a=declared_entity(st,3,1)
            b=declared_entity(st,3,2)
            x=facts_for(v,st,a)
            y=facts_for(v,st,b)
            if (x%spec%category/=floating.or.y%spec%category/=floating) error stop 'Lost shared type'
            k=x%spec%selector%first
            if (k==0.or.k/=y%spec%selector%first.or.k/=x%spec%selector%last) error stop 'Lost kind selector'
            if (.not.matches_key(v%text,v%lo(k),v%hi(k),'wp')) error stop 'Wrong kind token'
            if (x%rank/=1.or.x%shape%first/=st(3)%decl%attributes(1)%first+1) error stop 'Shared shape'
            if (y%rank/=2.or.y%shape%first/=b%name+1) error stop 'Entity shape override'
            x=facts_for(v,st,declared_entity(st,4,1))
            if (x%rank/=-1.or.x%shape%first==0) error stop 'Assumed rank'
            x=facts_for(v,st,declared_entity(st,5,1))
            if (x%rank/=0.or.x%shape%first/=0) error stop 'Scalar shape'
            if (x%spec%selector%last-x%spec%selector%first/=3) error stop 'Lost selector expression'
            x=facts_for(v,st,declared_entity(st,6,1))
            if (x%spec%category/=derived.or.x%spec%type_name/=st(6)%decl%spec%first+2) error stop 'Derived name'
            x = facts_for(v, st, declared_entity(st, 7, 1))
            if (x%rank /= 2) error stop 'Vector upper bound'
            x = facts_for(v, st, declared_entity(st, 7, 2))
            if (x%rank /= -1) error stop 'Inferred rank from incomplete shape'
            call local%build(st, v%hash, v, binding_only=.true.)
            k = st(8)%code + 1
            a = local%find(v%text, v%lo, v%hi, v%hash, k, st(8)%scope, host=.false.)
            if (a%statement /= 9 .or. a%name /= st(9)%decl%entities(1)%tokens%first) &
                error stop 'Separate shape displaced type declaration'
            x = facts_for(v, st, a)
            if (x%rank /= 2 .or. x%shape%first /= k+1 .or. x%shape%last /= v%stmt(9)) &
                error stop 'Lost standalone shape span'
        end associate
    end subroutine

    subroutine check_declaration_parts()
        character(*), parameter :: code = 'real, target, save, public, dimension(2), codimension[*] :: a,b,c,d,e; '// &
            'character :: x(2)[*]*(n+1)="a", y*3, z; integer :: ok, unfinished('
        type(source_file) :: file
        type(statement), allocatable :: st(:)
        type(span) :: shape, coshape, length
        integer :: tokens(len(code)), count, s
        logical :: callable

        file%text = transfer(code, [' '])
        call analyze_buffer('memory', options(), analysis_request(semantic=.true.), file, ok)
        if (.not. ok) error stop 'Declaration parts input'
        associate (v => file%index%view)
            call classify(v%text, v%lo, v%hi, v%hash, v%stmt, v%units, st)
            do s = 1, 3
                call declared_names(v%text, v%lo, v%hi, v%hash, v%stmt(s)+1, v%stmt(s+1), tokens, count, callable)
                if (s == 3) then
                    if (count /= 0 .or. st(s)%kind == stmt_declaration) error stop 'Partial declaration published'
                    cycle
                end if
                if (st(s)%kind /= stmt_declaration) error stop 'Missed declaration'
                if (count /= size(st(s)%decl%entities)) error stop 'Names-only count'
                if (any(tokens(:count) /= st(s)%decl%entities%tokens%first)) error stop 'Names-only positions'
            end do
            associate (d => st(1)%decl)
                if (size(d%attributes) /= 5 .or. size(d%entities) /= 5) error stop 'Declaration list growth'
                if (any(d%attributes%kind /= [attr_target, attr_save, attr_public, attr_dimension, attr_codimension])) &
                    error stop 'Attribute order'
                shape = d%entities(5)%shape()
                coshape = d%entities(5)%coshape()
                if (shape%first /= 0 .or. coshape%first /= 0) error stop 'Shared suffix repeated'
                shape = d%shape(5)
                coshape = d%coshape(5)
                if (shape%first /= d%attributes(4)%first+1 .or. coshape%last /= d%attributes(5)%last) &
                    error stop 'Inherited bounds'
            end associate
            associate (e => st(2)%decl%entities)
                shape = e(1)%shape()
                coshape = e(1)%coshape()
                length = e(1)%length_spec()
                if (shape%first /= e(1)%tokens%first+1 .or. shape%last+1 /= coshape%first) error stop 'Inline bounds'
                if (coshape%last+2 /= length%first .or. length%last+1 /= e(1)%initialization%first) &
                    error stop 'Character length boundaries'
                length = e(2)%length_spec()
                if (length%first == 0 .or. length%first /= length%last) error stop 'Literal character length'
                length = e(3)%length_spec()
                if (length%first /= 0) error stop 'Stale character length'
            end associate
        end associate
    end subroutine check_declaration_parts

    subroutine check_roles()
        integer :: role, mode

        do role = 1, role_count
            if (len_trim(role_label(role)) == 0) error stop 'Empty role label'
            if (any(role_label(:role-1) == role_label(role))) error stop 'Duplicate role label'
            mode = root_access(role)
            if (mode < 1 .or. mode > size(access_label)) error stop 'Missing root access mode'
        end do
        if (root_access(role_lhs) /= write_value .or. root_access(role_input) /= write_value) &
            error stop 'Expected a definition site'
        if (access_label(root_access(role_rhs)) /= 'read' .or. access_label(root_access(role_output)) /= 'read') &
            error stop 'Expected a value expression'
    end subroutine check_roles

    subroutine check_regions()
        type(statement), allocatable :: st(:)
        type(region_list) :: regions
        type(expression_tree) :: tree
        integer :: s,i
        associate(v=>source%index%view)
            call classify(v%text,v%lo,v%hi,v%hash,v%stmt,v%units,st)
            s=v%expansions(1)%statement
            call collect_regions(v,s,st(s),regions)
            if (regions%count/=1.or..not.regions%complete()) error stop 'Missing assignment region'
            associate(r=>regions%items(1))
                if (r%role /= role_rhs .or. r%tokens%first /= v%expansions(1)%first .or. r%tokens%last /= v%stmt(s+1)) &
                    error stop 'Wrong semantic region'
                call read_expression(v,r%tokens,tree)
                if (tree%count/=5.or.tree%status/=parse_complete) error stop 'Missing product tree'
                i=tree%root
                if (tree%nodes(i)%kind/=multiply.or.tree%nodes(i)%last/=r%tokens%last) error stop 'Outer product'
                i=tree%nodes(i)%child
                if (tree%nodes(i)%kind/=multiply.or.tree%nodes(i)%parent/=tree%root) error stop 'Left association'
                i=tree%nodes(i)%child
                if (tree%nodes(i)%kind/=literal_node.or.tree%nodes(i)%token/=r%tokens%first) error stop 'Macro literal'
            end associate
            call collect_regions(v,1,st(1),regions)
            if (regions%count/=0.or..not.regions%complete()) error stop 'Unexpected module expression'
        end associate
    end subroutine

    subroutine check_associations()
        character(*), parameter :: code='integer :: i; real :: x; associate(i=>x,x=>i); print *,i,x; end associate; end'
        type(source_file) :: file
        type(options) :: opts
        type(statement), allocatable :: st(:)
        type(local_names) :: local
        type(association_table) :: table
        type(region_list) :: regions
        type(expression_tree) :: tree
        type(type_fact), allocatable :: facts(:)
        integer :: j
        file%text=transfer(code,[' '])
        call analyze_buffer('memory',opts,analysis_request(semantic=.true.),file,ok)
        if (.not.ok) error stop 'ASSOCIATE input failed'
        associate(v=>file%index%view)
            call classify(v%text,v%lo,v%hi,v%hash,v%stmt,v%units,st)
            call local%build(st,v%hash)
            call collect_associations(v,st,local,table)
            if (table%count/=2) error stop 'Expected two associations'
            if (table%values(1)%category/=floating.or.table%values(2)%category/=whole) &
                error stop 'Selector captured a sibling association'
            call collect_regions(v,4,st(4),regions)
            if (regions%count/=2) error stop 'Missing output items'
            do j=1,2
                call read_expression(v,regions%items(j)%tokens,tree)
                if (tree%root==0) error stop 'Missing associate name'
                call infer_types(v,tree,st,st(4)%scope,local,facts,table)
                if (facts(tree%root)%associate_token/=table%names(j)%token) error stop 'Wrong alias identity'
            end do
        end associate
    end subroutine

    subroutine check_refresh()
        type(project_file), target :: files(1)
        type(unit_model), target :: external,import_group
        type(project_lookup) :: imports
        type(project_unit), allocatable :: units(:)
        type(binding_map) :: map
        type(source_file) :: file
        type(options) :: opts
        type(analysis_request) :: req
        character(*), parameter :: a='subroutine run; real f(2,2)        ; print *, f(1,2); end'
        character(*), parameter :: b='subroutine run; real, external::f,g; print *, f(1,2); end'
        opts%enabled=.true.
        req%semantic=.true.
        file%text=transfer(a,[' '])
        call analyze_buffer('memory',opts,req,file,ok)
        if (.not.ok) error stop 'Initial analysis failed'
        call summarize(file%index%view,files(1),ok)
        call imports%link(files,import_group,ok)
        if (.not.ok) error stop 'Cannot link imports'
        call imports%select_view(1,file%index%view,ok)
        if (.not.ok) error stop 'Rejected current import view'
        if (imports%allows_intrinsic(file%index%view,huge(0),'abs')) error stop 'Accepted unknown project scope'
        call collect_project(files,external,units,ok,bindings_only=.true.)
        if (.not.ok) error stop 'Cannot link snapshot'
        ! Same token count, spelling and offset at the use, different binding.
        file%text=transfer(b,[' '])
        call analyze_buffer('memory',opts,req,file,ok)
        if (.not.ok) error stop 'Changed source analysis failed'
        call imports%select_view(1,file%index%view,ok)
        if (ok) error stop 'Accepted stale import view'
        call file_bindings(units,1,file%index%view,map,ok)
        if (ok.or.allocated(map%slot)) error stop 'Projected stale binding'
        file%text=transfer(a,[' '])
        call opts%initial%define('FLAG','1')
        call analyze_buffer('memory',opts,req,file,ok)
        call file_bindings(units,1,file%index%view,map,ok)
        if (ok) error stop 'Accepted changed macro inputs'
        file%text=transfer('#if 1'//achar(10),[' '])
        call analyze_buffer('memory',opts,req,file,ok)
        if (ok.or.allocated(file%index%view%stmt).or.file%index%statements/=0) error stop 'Stale failed analysis'
        call opts%initial%undefine('FLAG')
        file%text=transfer(a,[' '])
        call analyze_buffer('memory',opts,req,file,ok)
        if (.not.ok) error stop 'Failed to recover'
        call file_bindings(units,1,file%index%view,map,ok)
        if (.not.ok.or..not.allocated(map%slot)) error stop 'Rejected identical reconstruction'
        if (count(map%slot/=0)/=1.or.map%answers(1)%kind/=data_binding) error stop 'Missing reconstructed binding'
        call file_bindings(units,2,file%index%view,map,ok)
        if (ok.or.allocated(map%slot)) error stop 'Invalid file accepted'
        file%text=transfer('! empty',[' '])
        call analyze_buffer('memory',opts,req,file,ok)
        call summarize(file%index%view,files(1),ok)
        call collect_project(files,external,units,ok,bindings_only=.true.)
        call file_bindings(units,1,file%index%view,map,ok)
        if (.not.ok.or.allocated(map%slot)) error stop 'Expected valid empty map'
        file%text=transfer(a,[' '])
        call analyze_buffer('memory',opts,req,file,ok)
        call file_bindings(units,1,file%index%view,map,ok)
        if (ok) error stop 'Accepted stale empty map'
    end subroutine

    subroutine check_snapshot()
        type(header_cache), target :: cache
        type(options) :: opts
        type(source_file) :: file
        type(analysis_request) :: req
        type(project_file), target :: files(1)
        type(project_unit), allocatable :: units(:)
        type(unit_model), target :: external
        type(binding_map) :: map
        character(64) :: path,headers(35)
        integer :: i,u,clock
        call system_clock(clock)
        cache%pinned=.true.
        opts%enabled=.true.
        opts%cache=>cache
        req=analysis_request(semantic=.true.,capture_headers=.true.)
        write(path,'(a,i0,a)') 'snapshot-',clock,'.F90'
        open(newunit=u,file=path,status='new')
        do i=1,35
            write(headers(i),'(i0,a)') i,'.'//trim(path)
            write(u,'(a)') '#include "'//trim(headers(i))//'"'
        end do
        write(u,'(a)') '#if FLAG','integer i','#endif','end'
        close(u)
        do i=1,35
            open(newunit=u,file=headers(i),status='new')
            if (i==35) write(u,'(a)') '!'//repeat(' ',65536),'#define FLAG 1'
            close(u)
        end do
        call analyze_file(trim(path),opts,req,file,ok)
        if (.not.ok.or.file%index%statements/=2) error stop 'Initial snapshot failed'
        call summarize(file%index%view,files(1),ok,history=file%history)
        call collect_project(files,external,units,ok,bindings_only=.true.)
        if (.not.ok) error stop 'Header project failed'
        ! A changed declaration in an include need not change any tokens
        ! in the main view. An uncached reconstruction must still reject it.
        open(newunit=u,file=headers(1),status='replace')
        write(u,'(a)') 'real x'
        close(u)
        nullify(opts%cache)
        call analyze_buffer(trim(path),opts,req,file,ok)
        if (.not.ok) error stop 'Header refresh failed'
        call file_bindings(units,1,file%index%view,map,ok)
        if (ok) error stop 'Stale header binding accepted'
        call summarize(file%index%view,files(1),ok,history=file%history,types=.true.)
        if (ok.or.files(1)%complete) error stop 'Typed sites accepted separate header snapshots'
        opts%cache=>cache
        open(newunit=u,file=path,status='old')
        close(u,status='delete')
        do i=1,35
            open(newunit=u,file=headers(i),status='old')
            close(u,status='delete')
        end do
        req%capture_headers=.false.
        call analyze_buffer(trim(path),opts,req,file,ok)
        if (.not.ok.or.file%index%statements/=2) error stop 'Snapshot reread changed input'
        call file_bindings(units,1,file%index%view,map,ok)
        if (.not.ok) error stop 'Rejected pinned header snapshot'
    end subroutine

    subroutine check_projection()
        character(*), parameter :: nl=achar(10), code='#define DUP(x) x+x'//nl//'#define QUOTE(x) "x"'//nl// &
            'subroutine run; real, external :: f; print *, DUP(f(1,2)), mystery(3), QUOTE(f(3)); end'
        type(source_file) :: file
        type(options) :: opts
        type(project_file), target :: files(1)
        type(project_unit), allocatable :: units(:)
        type(unit_model), target :: external
        type(binding_map) :: map
        type(binding_result) :: answer
        type(occurrence_set) :: hits
        integer :: left,status
        logical :: covered
        opts%enabled=.true.
        file%text=transfer(code,[' '])
        call analyze_buffer('lookup',opts,analysis_request(semantic=.true.),file,ok)
        if (.not.ok) error stop 'Projection input failed'
        associate(v=>file%index%view)
            call summarize(v,files(1),ok)
            call collect_project(files,external,units,ok,bindings_only=.true.)
            call file_bindings(units,1,v,map,ok)
            if (.not.ok) error stop 'Cannot map projected sites'
            call map%at(1,answer,covered)
            if (covered.or.answer%kind/=unbound) error stop 'Unindexed keyword reported as covered'
            left=index(code,'mystery')-1
            call v%occurrences(3,left,left+7,hits)
            call map%project_binding(hits,answer,status)
            if (status/=unresolved) error stop 'Unknown function mistaken for absent site'
            left=index(code,'f(3)')-1
            call v%occurrences(3,left,left+1,hits)
            call map%project_binding(hits,answer,status)
            if (.not.hits%opaque.or.status/=nonprojectable) error stop 'Opaque projection accepted'
            left=index(code,'f(1,2)')-1
            call v%occurrences(3,left,left+1,hits)
            if (size(hits%tokens)/=2) error stop 'Lost repeated argument'
            call map%project_binding(hits,answer,status)
            if (status/=projected.or..not.answer%callable()) error stop 'Missing repeated binding'
            map%answers(map%slot(hits%tokens(2)))%kind=data_binding
            call map%project_binding(hits,answer,status)
            if (status/=conflicting.or.answer%kind/=unbound) error stop 'Conflicting projection accepted'
            map%slot(hits%tokens(1))=0
            call map%project_binding(hits,answer,status)
            if (status/=uncovered.or.answer%kind/=unbound) error stop 'Partial projection accepted'
        end associate
    end subroutine

    subroutine check_site_forms()
        character(*), parameter :: code = 'module client; use provider, only: base; '// &
            'type, extends(base) :: child; end type; contains; subroutine run; '// &
            'type(base) :: x; call x%work(); call work(); z=f(y)+a+b; end; end module'
        type(project_file), target :: files(1)
        type(project_unit), allocatable :: units(:)
        type(unit_model), target :: external
        integer, parameter :: forms(*) = [site_type, site_dispatch, site_call, site_designator, &
                                           site_operand, site_operand, site_operand]

        call summarize_buffer(code, files(1), navigation=.true., operands=.true.)
        associate(scopes => files(1)%units)
            if (scopes(1)%sites(1)%form /= site_import) error stop 'Missing USE site'
            if (scopes(2)%sites(1)%form /= site_extends) error stop 'Missing parent type site'
            if (scopes(3)%count /= size(forms)) error stop 'Unexpected procedure site count'
            if (any(scopes(3)%sites(:size(forms))%form /= forms)) error stop 'Incorrect occurrence forms'
        end associate

        ! Only the bare CALL and the designator are eligible for call edges.
        call collect_project(files, external, units, ok)
        if (.not. ok) error stop 'Failed to link site forms'
        if (size(units(4)%calls) /= 2) error stop 'Non-call site contributed a call edge'
        if (units(4)%bindings(2)%kind /= unbound) error stop 'Component dispatch bound by spelling'
    end subroutine check_site_forms

    subroutine check_edges()
        type(project_file), target :: files(2)
        type(unit_model), target :: external
        type(project_unit), allocatable :: units(:)
        character(:), allocatable :: code,defs
        character(4) :: key
        integer :: i
        code='subroutine run;'
        defs=''
        do i=64,1,-1
            write(key,'(a,i3.3)') 'p',i
            code=code//'call '//key//';call P'//key(2:)//';block;call '//key//';end block;'
            defs=defs//'subroutine '//key//';end;'
        end do
        call summarize_buffer(code//'end',files(1))
        call summarize_buffer(defs,files(2))
        call collect_project(files,external,units,ok)
        if (.not.ok.or.size(units(2)%calls)/=64) error stop 'Duplicated edges'
        if (size(units(2)%bindings)/=192) error stop 'Lost repeated or block occurrences'
        do i=1,64
            write(key,'(a,i3.3)') 'p',i
            associate(d=>units(2)%unit,site=>units(2)%unit%sites(3*(64-i)+2))
                if (d%spellings(site%first:site%last)/='P'//key(2:)) error stop 'Lost occurrence spelling'
            end associate
            if (units(2)%calls(i)%label/=key) error stop 'Incorrect edge order'
            if (units(units(2)%calls(i)%target)%key/=key) error stop 'Incorrect sibling lookup'
        end do
    end subroutine
    subroutine check_membership()
        type(names) :: words
        character(32) :: key
        integer :: i,slot
        do i=4096,1,-1
            write(key,'(a,i4.4)') 'field_',i
            call words%add(trim(key),slot)
            if (slot/=4097-i) error stop 'Lost insertion order'
        end do
        call sort_names(words)
        do i=1,4096
            write(key,'(a,i4.4)') 'field_',i
            call words%add(key,slot)
            if (slot/=i) error stop 'Stale sorted membership index'
        end do
        if (words%n/=4096.or.words%has('field_4097')) error stop 'Incorrect membership'
    end subroutine

    subroutine check_bindings()
        type(project_file), target :: files(2)
        type(unit_model), target :: external
        type(project_unit), allocatable :: units(:)
        call summarize_buffer('subroutine run(cb); use api, only: table, pair; procedure(real) cb; '// &
            'real score; print *,table(1),table(2),max(1,2),cb(1),score(1),pair(1); '// &
            'block; use api; use other; call work; end block; end',files(1))
        call summarize_buffer('module api; real table(2); type pair; integer n; end type; '// &
            'contains; subroutine work; end; end module; module other; contains; subroutine work; end; '// &
            'end module; real function score(i); integer i; score=i; end',files(2))
        call collect_project(files,external,units,ok)
        if (.not.ok) error stop 'Binding project failed'
        associate(b=>units(2)%bindings)
            if (size(b)/=7) error stop 'Lost occurrences'
            if (any(b%kind/=[data_binding,data_binding,intrinsic_binding,indirect_binding, &
                procedure_binding,type_binding,ambiguous_binding])) error stop 'Incorrect occurrence binding'
            if (b(1)%owner/=b(2)%owner.or.b(1)%entity/=b(2)%entity) error stop 'Repeated reference changed identity'
            if (b(1)%numeric/=real_type.or.units(b(1)%owner)%key/='api') error stop 'Lost imported declaration'
            if (units(b(5)%owner)%key/='score') error stop 'Lost typed function'
        end associate
        if (size(units(2)%calls)/=2) error stop 'Non-call entered presentation edges'
    end subroutine

    subroutine check_headers()
        integer :: clock,src,h,i,stat
        character(48) :: base
        character(:), allocatable :: header,main
        type(options) :: opts
        call system_clock(clock)
        write(base,'(a,i0)') 'test-include-',clock
        header=trim(base)//'.h'
        main=trim(base)//'.F90'
        opts%enabled=.true.
        open(newunit=src,file=main,status='new')
        write(src,'(a)') '#include "'//header//'"','#if FLAG','integer i','#endif','end'
        close(src)
        do i=1,0,-1
            open(newunit=h,file=header,status='new')
            write(h,'(a,i0)') '#define FLAG ',i
            close(h)
            call analyze_file(main,opts,analysis_request(),source,ok)
            stat=source%index%statements
            open(newunit=h,file=header,status='old')
            close(h,status='delete')
            if (.not.ok.or.stat/=1+i) error stop 'Stale header contents'
        end do
        open(newunit=src,file=main,status='old')
        close(src,status='delete')
    end subroutine

    subroutine check_scopes()
        type(project_file), target :: files(2)
        type(unit_model), target :: external
        type(project_unit), allocatable :: units(:)
        integer :: i
        call summarize_buffer('module api; contains; subroutine work; end; end module; '// &
            'subroutine work; end; integer function max(a,b); integer a,b; max=-1; end',files(1))
        call summarize_buffer('use api, other=>work; call work; call other; print *, max(1,2); end; '// &
            'subroutine run; call work; block; use api, only: work; call work; end block; end; '// &
            'subroutine explicit; integer, external :: max; print *, max(1,2); end',files(2))
        call collect_project(files,external,units,ok)
        if (.not.ok) error stop 'Scope linking failed'
        if (units(6)%unit%kind/=stmt_program) error stop 'Lost unnamed program'
        do i=6,7
            if (size(units(i)%calls)/=2) error stop 'Lost scoped call or linked intrinsic'
            if (.not.any(units(i)%calls%target==3)) error stop 'Missing module work'
            if (.not.any(units(i)%calls%target==4)) error stop 'Missing external work'
        end do
        if (size(units(9)%calls)/=1) error stop 'Lost explicit external'
        if (units(9)%calls(1)%target/=5) error stop 'Wrong explicit external'
        deallocate(units)
        call summarize_buffer('subroutine run; call max; end; subroutine max; end',files(1))
        call collect_project(files(:1),external,units,ok)
        if (.not.ok) error stop 'Subroutine linking failed'
        if (size(units(2)%calls)/=1) error stop 'Mistook subroutine for intrinsic function'
        if (units(2)%calls(1)%target/=3) error stop 'Wrong MAX subroutine'
    end subroutine

    subroutine check_imports()
        type(project_file) :: files(64)
        integer :: i
        ! Concurrent independent summaries used to race in ifx's generated
        ! deep copy of the unrestricted USE array.
        !$omp parallel do
        do i=1,size(files)
            call summarize_buffer('subroutine run; use, intrinsic :: iso_fortran_env; '// &
                'use :: a, local=>remote; use b, only: x, operator(+), read(formatted); use, non_intrinsic :: c; '// &
                'block; use d, only:; use e, other=>remote; end block; end',files(i))
        end do
        !$omp end parallel do
        do i=1,size(files)
            if (files(i)%units(1)%imports%n /= 2) error stop 'Generic syntax introduced an ordinary name'
            associate(outer=>files(i)%units(1)%uses,inner=>files(i)%units(2)%uses)
                if (size(outer)/=3.or.size(inner)/=1) error stop 'Wrong wildcard scope or count'
                if (outer(1)%module_name/='iso_fortran_env') error stop 'Lost intrinsic module'
                if (outer(2)%module_name/='a'.or.outer(3)%module_name/='c'.or.inner(1)%module_name/='e') &
                    error stop 'Wrong wildcard order'
                if (.not.outer(2)%excluded%has('remote').or.outer(3)%excluded%has('remote').or. &
                    .not.inner(1)%excluded%has('remote')) error stop 'Lost or leaked USE rename'
            end associate
        end do
    end subroutine

    subroutine summarize_buffer(code,file,types,navigation,operands)
        character(*), intent(in) :: code
        type(project_file), intent(out) :: file
        logical, optional, intent(in) :: types,navigation,operands
        type(source_index) :: idx
        type(macro_table) :: macros
        character :: text(len(code))
        logical :: ok
        text=transfer(code,text)
        call index_buffer('memory',text,idx,ok,standard=.true.,physical_units=.false.,macros=macros)
        if (.not.ok) error stop 'Project source analysis failed'
        call summarize(idx%view,file,ok,types=types,navigation=navigation,operands=operands)
        if (.not.ok) error stop 'Project summary failed'
    end subroutine

    subroutine check_linked_types()
        character(*), parameter :: provider='module api; integer, parameter :: wp=8; '// &
            'type :: box; real(kind=WP), dimension(3) :: a,b(max(1,2),2); logical :: active; '// &
            'double precision :: d; real(kind=kind(1.0)) :: e; end type; end module'
        character(*), parameter :: client='module user; use api, only: grid=>box; integer, parameter :: wp=4; '// &
            'type(grid) :: x,y(2); dimension first(2); real first,last; dimension last(3); end module'
        type(project_file), target :: files(3)
        type(unit_model), target :: external
        type(project_unit), allocatable :: units(:)
        type(linked_type) :: info
        integer :: box,i
        ! Each source view is destroyed on return from summarize_buffer.
        call summarize_buffer(client,files(1),types=.true.)
        call summarize_buffer(provider,files(2),types=.true.)
        call collect_project(files(:2),external,units,ok,bindings_only=.true.)
        if (.not.ok) error stop 'Typed project failed'
        if (units(2)%unit%count/=1) error stop 'Expected one shared declaration type site'
        info=units(2)%type_of(units(2)%unit%objects%locate('x'))
        box=info%definition
        if (info%category/=derived.or.info%rank/=0.or.box==0) error stop 'Missing renamed type'
        if (units(box)%key/='box'.or.units(box)%file/=2) error stop 'Wrong type owner'
        info=units(2)%type_of(units(2)%unit%objects%locate('y'))
        if (info%definition/=box.or.info%rank/=1) error stop 'Lost shared type identity'
        do i=1,2
            info=units(box)%type_of(i)
            if (info%category/=floating.or.info%rank/=i) error stop 'Lost member rank'
            if (.not.allocated(info%selector)) error stop 'Missing member kind'
            if (info%selector/='WP') error stop 'Reinterpreted provider selector'
        end do
        info=units(box)%type_of(3)
        if (info%category/=boolean.or..not.info%default_kind) error stop 'Lost logical component'
        info=units(box)%type_of(4)
        if (.not.info%double_precision) error stop 'Lost double precision'
        info=units(box)%type_of(5)
        if (info%selector/='kind ( 1.0 )') error stop 'Lost selector on table growth'
        do i=4,5
            info=units(2)%type_of(i)
            if (info%rank /= 1 .or. info%category /= floating) error stop 'Lost separate DIMENSION rank'
        end do
        ! Link the same summary again with its provider absent.
        call collect_project(files(:1),external,units,ok,bindings_only=.true.)
        if (.not.ok) error stop 'Incomplete typed project failed'
        info=units(2)%type_of(2)
        if (info%category/=derived.or.info%definition/=0) error stop 'Stale type definition'
        call summarize_buffer(provider,files(3),types=.true.)
        call collect_project(files,external,units,ok,bindings_only=.true.)
        if (.not.ok) error stop 'Ambiguous typed project failed'
        info=units(2)%type_of(2)
        if (info%definition/=0) error stop 'Ambiguous type resolved to one provider'
        call summarize_buffer(provider,files(2))
        if (allocated(files(2)%units(2)%types)) error stop 'Unrequested type table'
        call collect_project(files(2:2),external,units,ok)
        if (.not.ok) error stop 'Untyped project failed'
        info=units(3)%type_of(1)
        if (info%category/=unknown.or.info%rank/=-1) error stop 'Unrequested facts'
    end subroutine

    subroutine check_project()
        type(project_file), target :: files(2)
        type(unit_model), target :: external
        type(project_unit), allocatable :: units(:)
        integer :: i,target
        call summarize_buffer('subroutine run; use iso_fortran_env; use api; real, external :: value; '// &
            'call work; call sum(); print *, value(1), max(1,2); end',files(1))
        call summarize_buffer('module api; contains; subroutine work; end; subroutine sum; end; end module; '// &
            'real function value(i); integer i; value=i; end',files(2))
        ! Neither the input buffers nor their token tables survive here.
        call collect_project(files,external,units,ok)
        if (.not.ok) error stop 'Project linking failed'
        if (size(units(2)%calls)/=3) error stop 'Expected three calls and no edge to intrinsic max'
        do i=1,3
            target=units(2)%calls(i)%target
            if (target==0) error stop 'Unresolved procedure'
            if (units(target)%file/=2.or.units(target)%key/=units(2)%calls(i)%label) error stop 'Wrong call target'
        end do
    end subroutine

    subroutine check_references()
        character(*), parameter :: code='subroutine run; real :: x, Y(2,2); block; real, external :: y; '// &
            'print *, y(1,2); end block; print *, y(1,2); end'
        character :: text(len(code))
        type(source_index) :: idx
        type(statement), allocatable :: st(:)
        type(local_names) :: full,stream
        type(entity_ref) :: ref
        integer :: scope,s,scratch(len(code))

        text=transfer(code,text)
        call index_buffer('memory',text,idx,ok,standard=.true.,physical_units=.true.)
        if (.not.ok) error stop 'In-memory analysis failed'
        associate(lo=>idx%lo,hi=>idx%hi,hash=>idx%hash,stmt=>idx%stmt(:idx%statements+1))
            call classify(text,lo,hi,hash,stmt,idx%units,st)
            call full%build(st,hash)
            call stream%init(idx%statements)
            scope=0
            do s=1,idx%statements
                if (st(s)%opens) call stream%enter(scope,s)
                if (st(s)%kind == stmt_declaration) call stream%declare(text, lo, hi, hash, stmt(s)+1, stmt(s+1), scope, s, scratch)
                if (s==5.or.s==7) then
                    t=stmt(s)+4
                    ref=full%find(text,lo,hi,hash,t,scope,host=.true.)
                    call check_ref(ref,s)
                    ref=stream%find(text,lo,hi,hash,t,scope,host=.true.)
                    call check_ref(ref,s)
                    if (s==5) then
                        ref=full%find(text,lo,hi,hash,st(2)%decl%entities(1)%tokens%first,scope,host=.false.)
                        if (ref%statement/=0) error stop 'Local-only lookup found a host declaration'
                    end if
                end if
                if (st(scope)%closing==s) call stream%leave(scope)
            end do
        end associate
    end subroutine

    subroutine check_ref(ref,s)
        type(entity_ref), intent(in) :: ref
        integer, intent(in) :: s
        if (s==5) then
            if (ref%scope/=3.or.ref%statement/=4.or.ref%entity/=1.or..not.ref%callable) error stop 'Wrong block procedure'
        else
            if (ref%scope/=1.or.ref%statement/=2.or.ref%entity/=2.or.ref%callable) error stop 'Wrong host array'
        end if
    end subroutine
end program
