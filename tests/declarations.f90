! Statement readers, declarations and local scope lookup.
program test_declarations
    use frontend, only: analysis_request, source_file, analyze_buffer, index_buffer, source_index
    use preprocessing, only: options
    use expression_regions, only: region_list, collect_regions
    use declared_types, only: floating, declared_entity, declaration_facts, facts_for, derived, entity_ref
    use symbols, only: local_names
    use bulk_scanner, only: matches_key
    use syntax, only: statement, classify
    use declarations, only: span, declared_names, attr_dimension, attr_codimension, attr_target, attr_save, &
        attr_public
    use flint_statements, only: stmt_declaration
    implicit none
    call check_name_comparison()
    call check_header_readers()
    call check_action_parts()
    call check_declaration_facts()
    call check_declaration_parts()
    call check_references()
contains
    subroutine check_name_comparison()
        use declarations, only: same_name
        ! Deliberately collide all hashes to exercise the spelling comparison.
        character, parameter :: text(*) = ['A','b','a','B','a','c','a']
        integer, parameter :: lo(*)=[1,3,5,7], hi(*)=[2,4,6,7], hash(4)=1
        if (.not.same_name(text,lo,hi,hash,1,2)) error stop 'Case folding failed'
        if (same_name(text,lo,hi,hash,1,3)) error stop 'Hash collision matched'
        if (same_name(text,lo,hi,hash,1,4)) error stop 'Prefix matched'
    end subroutine

    subroutine check_header_readers()
        use header_syntax, only: header_spec, read_header
        use statement_forms, only: statement_form, read_form
        logical :: ok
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
    end subroutine check_header_readers

    subroutine check_action_parts()
        use statement_forms, only: statement_form, read_form
        use flint_roles, only: role_argument, role_callee, role_allocate, role_stat
        logical :: ok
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
    end subroutine check_action_parts

    subroutine check_declaration_facts()
        logical :: ok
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
    end subroutine check_declaration_facts

    subroutine check_declaration_parts()
        logical :: ok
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

    subroutine check_references()
        logical :: ok
        character(*), parameter :: code='subroutine run; real :: x, Y(2,2); block; real, external :: y; '// &
            'print *, y(1,2); end block; print *, y(1,2); end'
        character :: text(len(code))
        type(source_index) :: idx
        type(statement), allocatable :: st(:)
        type(local_names) :: full,stream
        type(entity_ref) :: ref
        integer :: scope,s,t,scratch(len(code))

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
    end subroutine check_references

    subroutine check_ref(ref,s)
        type(entity_ref), intent(in) :: ref
        integer, intent(in) :: s
        if (s==5) then
            if (ref%scope/=3.or.ref%statement/=4.or.ref%entity/=1.or..not.ref%callable) error stop 'Wrong block procedure'
        else
            if (ref%scope/=1.or.ref%statement/=2.or.ref%entity/=2.or.ref%callable) error stop 'Wrong host array'
        end if
    end subroutine check_ref
end program test_declarations
