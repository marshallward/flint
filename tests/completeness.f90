! Narrow witnesses for J3/24-007. Require positive controls and report
! open questions separately so improving an answer is never a regression.
program test_completeness
    use flint_semantics, only: semantic_index, analysis_file, region_list, expression_tree, reference_binding, &
        type_fact, reference_node, data_binding, statement_effects, effect_workspace, arguments_valid, is_assumed_size
    use flint_semantics, only: statement_form, expression_requirement, name_node, header_spec, component_node
    use flint_semantics, only: assignment_check, assignment_valid, assignment_invalid, assignment_unknown, &
        assignment_unchecked, assignment_types, assignment_rank, assignment_shape, assignment_destination, &
        assignment_assumed_size, assignment_elemental, assignment_dispatch
    use flint_statements, only: stmt_assignment, stmt_read, stmt_call, stmt_end_construct, stmt_deallocate, stmt_if_stmt
    use flint_statements, only: stmt_where_stmt, stmt_forall_stmt, stmt_write
    use flint_effects, only: effect_allocate, effect_deallocate, effect_associate, effect_disassociate, effect_target, &
        select_vector, mask_true, phase_success, phase_completion, phase_error, phase_termination
    use flint_flow, only: flow_cursor
    use flint_analysis, only: analysis_set
    use binding_maps, only: procedure_binding
    use declarations, only: attr_volatile
    use flint_roles, only: role_pointer, role_target
    use flint_effects, only: effect_define, effect_read, effect_invoke, effect_finalize, effect_undefine, &
        phase_entry, evidence_implicit, select_index, gap_io, gap_implicit, gap_body, gap_control, gap_alias
    use declared_types, only: whole, boolean, floating, is_pointer, is_target, is_allocatable, is_unlimited, is_procedure
    use flint_source, only: source_file, token
    use flint_lexical, only: lexical_form
    implicit none
    type(analysis_file), target :: file
    type(semantic_index), target :: idx
    type(region_list) :: regions
    type(expression_tree) :: tree
    type(reference_binding), allocatable :: refs(:)
    type(reference_binding) :: call_ref
    type(assignment_check) :: verdict
    type(type_fact), allocatable :: facts(:)
    type(statement_effects) :: r
    type(effect_workspace) :: w
    type(statement_form) :: form_detail
    type(expression_requirement) :: requirement
    integer, allocatable :: slots(:)
    integer :: root,i
    logical :: found

    block
        type(source_file) :: source
        type(token) :: word
        type(lexical_form) :: form
        logical :: ok
        call source%load_string('names.f90',repeat('x',63)//'; '//repeat('y',64)//'; 00001; 00000',ok)
        if (.not.ok.or.source%token_count()/=4) error stop 'lexical input'
        word=source%token(1)
        call word%lexical(form)
        if (form%rule/=603.or.form%constraint/=0) error stop '63 letters'
        word=source%token(2)
        call word%lexical(form)
        call report('name-limit',form%constraint==601,.true.)
        word=source%token(3)
        call word%lexical(form,label=.true.)
        if (form%rule/=611.or.form%constraint/=0) error stop 'nonzero label'
        word=source%token(4)
        call word%lexical(form,label=.true.)
        call report('zero-label',form%constraint==603,.true.)
    end block

    call inspect('program p; integer a(4),i; i=1; a(i)=1; end',4,stmt_assignment)
    if (regions%count/=2) error stop 'R1033 operands'
    call idx%parse(4,regions%items(1),tree)
    root=tree%root
    if (root==0) error stop 'R911 parse'
    call report('reference',tree%nodes(root)%kind==reference_node,.true.)
    call idx%bind(4,tree,refs)
    call report('array-binding',refs(root)%kind==data_binding,.true.)
    call idx%infer(4,regions%items(1),tree,facts,refs,resolve_data=.true.)
    call report('scalar-element',facts(root)%category==whole.and.facts(root)%rank==0,.true.)
    if (refs(root)%declaration_token==0) error stop 'R911 declaration'
    if (r%nselections/=1) error stop 'R921 selection'
    call report('element',r%selections(1)%kind==select_index.and.has(effect_define,'a').and.has(effect_read,'i'),.true.)

    call inspect('program p; integer :: x=1,y; call copy(b=y,a=x); contains; subroutine copy(a,b); '// &
        'integer,intent(in)::a; integer,intent(out)::b; b=a; end subroutine; end',3,stmt_call)
    call_ref=idx%call_binding(3,slots)
    if (.not.allocated(slots)) error stop 'R1523 missing mapping'
    if (size(slots)/=2) error stop 'R1523 mapping size'
    if (any(slots/=[2,1]).or.call_ref%argument_status/=arguments_valid) error stop 'R1523 mapping'
    call report('out-entry',has(effect_undefine,'y',phase_entry).and..not.has(effect_undefine,'x'),.true.)

    call inspect('program p; integer x,ios; read(*,*,iostat=ios) x; end',3,stmt_read)
    call report('input-status',has(effect_define,'ios').and.has(effect_define,'x'),.true.)
    call inspect('program p; integer x; namelist /g/ x; read(*,nml=g); end',4,stmt_read)
    call idx%form(3,form_detail)
    if (form_detail%count/=2) error stop 'namelist form'
    call report('namelist-form',form_detail%complete.and.form_detail%rule==871.and. &
        form_detail%parts(2)%rule==872.and.idx%spelling(form_detail%parts(2)%tokens%first)=='x',.true.)
    call report('namelist',has(effect_define,'x',phase_success,evidence_implicit).and. &
        has(effect_undefine,'x',phase_error),.true.,gap_io)
    call inspect('program p; integer x,y; namelist /g/ x,/h/ y; write(*,nml=h); end',4,stmt_write)
    if (.not.has(effect_read,'y').or.has(effect_read,'x').or.has(effect_define,'y')) error stop 'namelist group'
    call inspect('integer x,y; namelist /g/ x; namelist /g/ y; read(*,g); end',4,stmt_read)
    if (.not.has(effect_define,'x').or..not.has(effect_define,'y')) error stop 'positional namelist'

    call inspect('module m; type t; integer n; end type; interface assignment(=); module procedure put; '// &
        'end interface; contains; subroutine run(x); type(t) x; x=1; end subroutine; '// &
        'subroutine put(x,n); type(t),intent(out)::x; integer,intent(in)::n; x%n=n; end subroutine; end module', &
        11,stmt_assignment)
    call report('defined-assignment',has(effect_invoke,'put',evidence=evidence_implicit),.true.,gap_implicit)
    verdict=idx%assignment(11)
    call report('assignment-specific',verdict%status==assignment_valid.and.verdict%specific%local_subroutine==13.and. &
        has(effect_undefine,'x',phase_entry),.true.)

    call inspect('program p; logical y; integer z; y=.true..or.f(z); contains; logical function f(a); '// &
        'integer,intent(inout)::a; a=1; f=.true.; end function; end',4,stmt_assignment)
    if (.not.has(effect_invoke,'f')) error stop 'missing function call'
    call report('optional-evaluation',has(effect_undefine,'z',phase_completion,evidence_implicit),gap=gap_body)
    call inspect('program p; logical y; integer z; y=f(z); contains; logical function f(a); '// &
        'integer,intent(inout)::a; a=1; f=.true.; end function; end',4,stmt_assignment)
    if (has(effect_undefine,'z',phase_completion)) error stop 'required operand'
    call inspect('program p; logical y; integer z; y=f(z).or.(.false.); contains; logical function f(a); '// &
        'integer,intent(inout)::a; a=1; f=.true.; end function; end',4,stmt_assignment)
    if (has(effect_undefine,'z',phase_completion)) error stop 'required logical operand'

    call inspect('module m; type t; integer n; contains; final :: finish; end type; contains; '// &
        'subroutine run; block; type(t) x; x%n=1; end block; end subroutine; '// &
        'subroutine finish(a); type(t) a; end subroutine; end module',12,stmt_end_construct)
    call report('block-final',has(effect_finalize,'x',phase_termination).and.has(effect_invoke,'finish'),gap=gap_control)
    call inspect('module m; type t; integer n; contains; final :: finish; end type; contains; '// &
        'subroutine run; block; type(t),save::x; x%n=1; end block; end subroutine; '// &
        'subroutine finish(a); type(t) a; end subroutine; end module',12,stmt_end_construct)
    if (has(effect_finalize,'x').or.has(effect_invoke,'finish')) error stop 'saved block object'
    call inspect('program p; block; integer,allocatable::x(:),y(:); save :: y; end block; end',5,stmt_end_construct)
    if (has(effect_deallocate,'y').or..not.has(effect_deallocate,'x')) error stop 'separate SAVE'

    call inspect('program p; complex z; z%re=1.; end',3,stmt_assignment)
    found=.false.
    do i=1,r%count
        if (r%events(i)%operation/=effect_define.or.r%events(i)%subject==0) cycle
        associate(o=>r%subjects(r%events(i)%subject))
            if (o%selected.and.o%root%declaration_token/=0.and.o%first<=o%last) found=.true.
        end associate
    end do
    call report('complex-part',found,.true.)

    call inspect('program p; integer i; real x; equivalence(i,x); i=1; end',5,stmt_assignment)
    if (.not.has(effect_define,'i')) error stop 'missing equivalenced definition'
    call report('overlay',has(effect_undefine,'x'),gap=gap_alias)
    call inspect('program p; integer a,b; real x; equivalence(a,b),(b,x); a=1; end',5,stmt_assignment)
    if (has(effect_undefine,'b').or..not.has(effect_undefine,'x')) error stop 'transitive overlay'

    call inspect('program p; integer,allocatable::a(:); allocate(a(2)); deallocate(a); end',4,stmt_deallocate)
    call report('deallocate',has(effect_undefine,'a'),.true.)

    ! Intentionally invalid inputs. Separate available evidence from
    ! the verdict of the generic expression requirement inquiry.
    call inspect('program p; integer i; if(1) i=2; end',3,stmt_if_stmt)
    call idx%requirement(3,regions%items(1),requirement)
    call idx%expression(3,regions%items(1),tree,facts,refs)
    if (tree%root==0) error stop 'C1007 missing condition'
    call report('condition',requirement%compare(facts(tree%root))=='conflict',.true.)
    call inspect('subroutine bad(a); integer a(*); a=0; end',3,stmt_assignment)
    call idx%expression(3,regions%items(1),tree,facts,refs,resolve_data=.true.)
    if (tree%root==0) error stop 'C1015 missing LHS'
    call report('assumed-size',iand(refs(tree%root)%attributes,is_assumed_size)/=0,.true.)
    call idx%requirement(3,regions%items(1),requirement)
    call report('whole-lhs',requirement%compare(facts(tree%root))=='conflict')
    call report('assignment-c1015',checked(assignment_invalid,assignment_assumed_size),.true.)
    call assignments()
    call linked_assignment()
    call pointer_assignments()
    call controlled_assignments()
    call declaration_review()
    call shape_review()
    call scope_review()
    call storage_review()
    call linked_declarations()
    call inherited_declarations()
    call linked_storage()
    call lifetime_review()
contains
    subroutine lifetime_review()
        use flint_statements, only: stmt_subroutine,stmt_block,stmt_end,stmt_declaration
        use flint_effects, only: select_component,phase_initial
        integer :: j
        call inspect('subroutine s(arg,input); type t; integer :: n=3; integer m; integer,pointer :: p=>null(); '// &
            'end type; type(t) x,y,arg,input; intent(out) arg; intent(in) input; save y; type(t),allocatable::a; '// &
            'integer :: z=2; integer k; data k/4/; return; end',1,stmt_subroutine)
        call report('entry-default',has(effect_define,'x',phase_entry,evidence_implicit).and. &
            .not.has(effect_define,'y').and..not.has(effect_define,'a'))
        call report('entry-out',has(effect_define,'arg',phase_entry).and..not.has(effect_define,'input'))
        call report('entry-null',has(effect_disassociate,'x',phase_entry).and..not.has(effect_disassociate,'y'))
        call report('entry-saved',.not.has(effect_define,'z').and..not.has(effect_define,'k').and.has(effect_define,'x'))
        do j=1,r%count
            if (r%events(j)%operation/=effect_define) cycle
            associate(o=>r%subjects(r%events(j)%subject))
                if (o%last/=o%first) error stop 'default initialization of entire object'
                if (r%selections(o%first)%kind/=select_component.or. &
                    idx%spelling(r%selections(o%first)%tokens%first)/='n') error stop 'wrong default component'
            end associate
        end do
        call idx%statement_effects(16,r,w)
        if (has(effect_undefine,'arg').or.has(effect_undefine,'input')) error stop 'dummy cleanup'
        call idx%statement_effects(1,r,w)
        if (.not.has(effect_define,'x',phase_entry)) error stop 'reused lifetime plan'
        call inspect('subroutine s; type t; integer :: n=1; end type; type outer; type(t) inner; end type; '// &
            'block; type(outer) x; end block; end',8,stmt_block)
        call report('entry-block',has(effect_define,'x',phase_entry).and.r%nselections>=2)
        call inspect('subroutine s; integer a(0),b; character(0) text; end',4,stmt_end)
        call report('exit-empty',has(effect_undefine,'b').and..not.has(effect_undefine,'a').and. &
            .not.has(effect_undefine,'text'))
        call inspect('subroutine s; integer,target :: x=1; integer,pointer :: p=>x,q=>null(); integer a(2),b; '// &
            'data a(1),b/2,3/; end',2,stmt_declaration)
        call report('initial-decl',has(effect_define,'x',phase_initial).and..not.has(effect_define,'x',phase_entry))
        call idx%statement_effects(3,r,w)
        call report('initial-pointer',has(effect_associate,'p',phase_initial).and.has(effect_disassociate,'q',phase_initial) &
            .and..not.has(effect_define,'x'))
        call idx%statement_effects(5,r,w)
        call report('initial-data',has(effect_define,'b',phase_initial).and..not.has(effect_define,'a'))
    end subroutine

    subroutine linked_storage()
        use flint_semantics, only: storage_info,numeric_storage,character_storage
        type(analysis_set), target :: project
        type(analysis_file), target :: provider
        type(storage_info) :: q
        logical :: ok
        call project%reserve(2)
        call provider%load_string('second.f90','subroutine second; integer i(4),j,k(3),m(2); character(4) c; '// &
            'common /buf/i /small/j /mixed/c /ext/k //m; integer t,v; common /data/t /other/v; '// &
            'bind(c) /data/,/other/; end',ok)
        call project%capture(2,provider,ok,types=.true.,operands=.false.)
        if (.not.ok) error stop 'common provider'
        call file%load_string('first.f90','subroutine first; double precision x; complex z; integer y(2),a(4),b,c(3),d; '// &
            'common /BUF/x /small/y /mixed/a /ext/b //d; common /buf/z; equivalence(b,c(1)); save /buf/; '// &
            "integer t,v; common /data/t /other/v; bind(c,name='Data') /data/; bind(c,name=' other ') /other/; target v; end",ok)
        call project%capture(1,file,ok,types=.true.,operands=.false.)
        if (.not.ok) error stop 'common consumer'
        call project%link(.true.,ok)
        if (.not.ok) error stop 'common link'
        call project%select_file(1,file,ok)
        if (.not.ok) error stop 'common selection'
        call idx%build(file,lookup=project%imports)
        q=idx%storage(3,1)
        call report('layout-numeric',q%unit==numeric_storage.and.q%offset==2.and.q%units==2.and.q%total==4.and. &
            q%peers==1.and..not.q%size_conflict.and..not.q%unit_conflict)
        call report('layout-save',q%save_conflict.and.q%saved)
        q=idx%storage(4,1)
        call report('layout-size',q%size_conflict.and.q%total==2)
        q=idx%storage(4,2)
        call report('layout-mixed',q%unit_conflict.and..not.q%size_conflict)
        q=idx%storage(4,4)
        call report('layout-extension',q%offset==0.and.q%total==3.and.q%peers==1.and..not.q%size_conflict)
        q=idx%storage(4,5)
        call report('layout-blank',q%blank_common.and.q%peers==1.and..not.q%size_conflict)
        q=idx%storage(9,1)
        call report('layout-label',q%bind_conflict.and..not.q%save_conflict)
        q=idx%storage(9,2)
        call report('layout-target',q%target_conflict.and..not.q%bind_conflict)
        call project%select_file(2,provider,ok)
        if (.not.ok) error stop 'common reverse selection'
        call idx%build(provider,lookup=project%imports)
        q=idx%storage(2,1)
        if (.not.q%save_conflict.or.q%saved) error stop 'linked SAVE changed local evidence'
        q=idx%storage(3,1)
        if (q%unit/=character_storage.or..not.q%unit_conflict) error stop 'character storage'
        call inspect('subroutine s; integer a(0:1,3),b(3),c; equivalence(a(1,2),b(2)),(b(3),c); c=a(1,2); end',4,stmt_assignment)
        q=idx%storage(2,3)
        call report('layout-offset',q%offset==4.and.q%units==1.and.q%total==6)
        call inspect('subroutine s; integer a(3),b; common /x/b; equivalence(a(2),b); b=1; end',5,stmt_assignment)
        q=idx%storage(2,1)
        call report('layout-before',q%layout_conflict.and.q%offset<0)
        call inspect('subroutine s; integer(kind=8) a; integer b; common /x/a,b; b=1; end',5,stmt_assignment)
        q=idx%storage(3,1)
        call report('layout-unknown',q%incomplete.and.q%offset<0.and.q%total<0)
        call inspect("subroutine s; character(6) a; character(2) b; equivalence(a(3:4),b); b='hi'; end",5,stmt_assignment)
        q=idx%storage(3,1)
        call report('layout-substring',q%unit==character_storage.and.q%offset==2.and.q%total==6)
        call inspect('subroutine s; integer a(5); real b(3); equivalence(a(2),b(1)); a(4)=1; end',5,stmt_assignment)
        call report('layout-shift',has(effect_undefine,'b').and.r%nselections==2)
        if (r%nselections==2) then
            if (r%selections(2)%bounds%lower/=3.or.r%selections(2)%tokens%first/=0) error stop 'derived selector provenance'
        end if
        call inspect('subroutine s; double precision x; integer y(2); equivalence(x,y); x=1d0; end',5,stmt_assignment)
        call report('layout-double',has(effect_undefine,'y').and.r%nselections==2)
        call inspect('subroutine s; complex x; real y(2); equivalence(x,y); x=(1.,0.); end',5,stmt_assignment)
        call report('layout-complex',has(effect_define,'y').and.r%nselections==2.and..not.has(effect_undefine,'y'))
        call inspect('subroutine s; type pair; sequence; integer n; real v(2); end type; '// &
            'type(pair) p(2); integer i; common /buf/p,i; i=1; end',10,stmt_assignment)
        q=idx%storage(8,1)
        call report('layout-sequence',q%unit==numeric_storage.and.q%offset==6.and.q%total==7)
    end subroutine

    subroutine inherited_declarations()
        use declared_types, only: is_input
        type(analysis_set), target :: project
        type(analysis_file), target :: provider
        type(type_fact) :: f
        type(reference_binding) :: b
        integer :: origin,t
        logical :: ok
        call project%reserve(2)
        call provider%load_string('parent.f90','module parent; real x; interface; '// &
            'module function pick(x) result(y); integer,intent(in)::x; integer y; integer hidden; '// &
            'end function; end interface; end module',ok)
        call project%capture(2,provider,ok,types=.true.,operands=.false.)
        if (.not.ok) error stop 'ancestor declaration capture'
        call file%load_string('child.f90','submodule(parent) child; contains; module procedure pick; '// &
            'y=x; x=1; y=hidden; end procedure; end submodule',ok)
        call project%capture(1,file,ok,types=.true.,operands=.false.)
        if (.not.ok) error stop 'separate procedure capture'
        call project%link(.true.,ok)
        if (.not.ok) error stop 'ancestor link'
        call project%select_file(1,file,ok)
        if (.not.ok) error stop 'separate procedure selection'
        call idx%build(file,lookup=project%imports)
        call idx%statement_effects(4,r,w)
        call idx%regions(4,regions,access=.true.)
        call operand(2,f,b)
        call idx%declaration(b,origin,t)
        call report('attr-inherit',f%category==whole.and.iand(b%attributes,is_input)/=0.and.origin==2.and.t>0.and. &
            .not.b%use_associated.and.b%declaration_token==0)
        call operand(1,f,b)
        call idx%declaration(b,origin,t)
        call report('attr-inherit-result',f%category==whole.and.origin==2.and.t>0.and.has(effect_define,'y'))
        verdict=idx%assignment(5)
        call report('attr-inherit-input',verdict%status==assignment_invalid.and.verdict%reason==assignment_destination)
        call idx%statement_effects(6,r,w)
        call idx%regions(6,regions,access=.true.)
        call operand(2,f,b)
        if (b%object_slot/=0) error stop 'interface local leaked into separate body'
    end subroutine

    logical function checked(status,reason)
        integer, intent(in) :: status,reason
        verdict=idx%assignment(r%statement)
        checked=verdict%status==status.and.verdict%reason==reason
        if (.not.checked) print *,r%statement,verdict%status,verdict%reason
    end function

    subroutine linked_assignment()
        type(analysis_set), target :: project
        type(analysis_file), target :: provider
        logical :: ok
        integer :: owner
        call project%reserve(2)
        call provider%load_string('producer.f90','module m; private; public :: t, assignment(=); '// &
            'type t; integer n; end type; interface assignment(=); module procedure from_real,put; end interface; '// &
            'contains; subroutine put(x,n); type(t),intent(out)::x; integer,intent(in)::n; x%n=n; end subroutine; '// &
            'subroutine from_real(x,n); type(t),intent(out)::x; real,intent(in)::n; x%n=int(n); end subroutine; end module',ok)
        if (.not.ok) error stop 'assignment source'
        call project%capture(2,provider,ok,types=.true.,operands=.false.)
        if (.not.ok) error stop 'assignment capture'
        call file%load_string('consumer.f90','program p; use m,only:t,assignment(=); type(t) x; x=1; x=1.0; end',ok)
        if (.not.ok) error stop 'assignment consumer'
        call project%capture(1,file,ok,types=.true.,operands=.false.)
        if (.not.ok) error stop 'assignment consumer capture'
        call project%link(.true.,ok)
        if (.not.ok) error stop 'assignment link'
        call project%select_file(1,file,ok)
        if (.not.ok) error stop 'assignment view'
        call idx%build(file,lookup=project%imports)
        call idx%statement_effects(4,r,w)
        verdict=idx%assignment(4)
        owner=verdict%specific%project_subroutine
        if (owner==0.or.verdict%status/=assignment_valid) error stop 'linked assignment specific'
        verdict=idx%assignment(5)
        call report('linked-assignment',verdict%status==assignment_valid.and.verdict%specific%project_subroutine/=0.and. &
            verdict%specific%project_subroutine/=owner.and.has(effect_invoke,'=',evidence=evidence_implicit),.true.)
    end subroutine

    ! Inspect the evidence available to a client before any comparison
    ! between operands. Neither operand in isolation establishes validity.
    subroutine operand(pos,f,b)
        integer, intent(in) :: pos
        type(type_fact), intent(out) :: f
        type(reference_binding), intent(out) :: b
        if (pos>regions%count) error stop 'missing assignment operand'
        call idx%expression(r%statement,regions%items(pos),tree,facts,refs,resolve_data=.true.)
        if (tree%root==0) error stop 'assignment operand failed to parse'
        f=facts(tree%root)
        b=refs(tree%root)
    end subroutine

    integer function preliminary(pos) result(kind)
        integer, intent(in) :: pos
        if (pos>regions%count) error stop 'missing binding operand'
        call idx%parse(r%statement,regions%items(pos),tree)
        if (tree%root==0) error stop 'missing reference tree'
        call idx%bind(r%statement,tree,refs)
        kind=refs(tree%root)%kind
    end function

    subroutine assignments()
        type(type_fact) :: lhs,rhs
        type(reference_binding) :: a,b
        type(flow_cursor) :: cursor
        integer :: j

        call inspect('subroutine s(a); integer,intent(in out)::a; a=a+1; end',3,stmt_assignment)
        if (.not.checked(assignment_valid,0)) error stop 'split intent in out'
        call inspect('subroutine s(a); intent(in out) a; integer a; a=1; end',4,stmt_assignment)
        if (.not.checked(assignment_valid,0)) error stop 'separate intent in out'
        call inspect('program p; external f; logical f,b; b=f(1); end',4,stmt_assignment)
        if (.not.checked(assignment_valid,0)) error stop 'typed external scalar result'
        call inspect('program p; integer a(3),v(2); a(v)=1; end',3,stmt_assignment)
        if (.not.checked(assignment_unknown,assignment_destination)) error stop 'possible repeated vector index'
        call inspect('subroutine s(a); integer a(*); a(1)=0; end',3,stmt_assignment)
        if (.not.checked(assignment_valid,0)) error stop 'element assignment'
        call operand(1,lhs,a)
        call report('element-lhs',lhs%rank==0.and.tree%nodes(tree%root)%kind==reference_node.and. &
            has(effect_define,'a'),.true.)

        call inspect('program p; integer a(2); a=1.5; end',3,stmt_assignment)
        call report('assignment-numeric',checked(assignment_valid,0),.true.)
        call operand(1,lhs,a)
        call operand(2,rhs,b)
        call report('scalar-expansion',lhs%rank==1.and.rhs%rank==0.and.lhs%category==whole.and. &
            rhs%category==floating.and.has(effect_define,'a'),.true.)
        ! Each operand is legal by itself in both of the next assignments.
        call inspect('program p; integer a; a=[1,2]; end',3,stmt_assignment)
        call report('assignment-rank',checked(assignment_invalid,assignment_rank),.true.)
        call operand(1,lhs,a)
        call operand(2,rhs,b)
        call report('array-to-scalar',lhs%rank==0.and.rhs%rank==1,.true.)
        call inspect('program p; integer a; a=.true.; end',3,stmt_assignment)
        call report('assignment-types',checked(assignment_invalid,assignment_types),.true.)
        call operand(1,lhs,a)
        call operand(2,rhs,b)
        call report('type-mismatch',lhs%category==whole.and.rhs%category==boolean,.true.)

        call inspect('subroutine s(x,y); integer x(:),y(:); x=y; end',3,stmt_assignment)
        call report('assignment-runtime',checked(assignment_unknown,assignment_shape),.true.)
        call operand(1,lhs,a)
        call operand(2,rhs,b)
        call report('runtime-shape',lhs%rank==1.and.rhs%rank==1.and.a%declared_shape%first>0.and. &
            b%declared_shape%first>0,.true.)
        call inspect('program p; integer a(2,3),b(3,2); a=b; end',3,stmt_assignment)
        call report('assignment-extents',checked(assignment_invalid,assignment_shape),.true.)
        call inspect('program p; integer a(2); a=[1,2,3]; end',3,stmt_assignment)
        if (.not.checked(assignment_invalid,assignment_shape)) error stop 'constructor extent'
        call inspect('subroutine s(x); integer,intent(in)::x; x=0; end',3,stmt_assignment)
        if (.not.checked(assignment_invalid,assignment_destination)) error stop 'INTENT(IN)'
        call inspect('program p; use absent,only:assignment(=); integer x; x=1; end',4,stmt_assignment)
        if (.not.checked(assignment_unknown,assignment_dispatch)) error stop 'missing assignment provider'
        call inspect('program p; integer,allocatable::a(:); a=[1,2]; end',3,stmt_assignment)
        if (.not.checked(assignment_valid,0)) error stop 'reallocation'
        call operand(1,lhs,a)
        call report('whole-allocatable',iand(a%attributes,is_allocatable)/=0.and.has(effect_allocate,'a').and. &
            has(effect_define,'a'),.true.)
        call inspect('program p; integer,allocatable::a(:); allocate(a(2)); a(:)=[1,2]; end',4,stmt_assignment)
        if (.not.has(effect_define,'a')) error stop 'missing section write'
        call report('section-allocatable',.not.has(effect_allocate,'a').and..not.has(effect_deallocate,'a'),.true.)
        call inspect("program p; character(:),allocatable::s; s='abc'; s(:)='x'; end",4,stmt_assignment)
        call operand(2,rhs,b)
        call report('fixed-substring',rhs%char_length==1.and.has(effect_define,'s').and. &
            .not.has(effect_allocate,'s').and..not.has(effect_deallocate,'s'),.true.)

        ! Check the read before committing the write even when the event
        ! for the LHS occurs first in storage order.
        call inspect('program p; integer a(4); a=0; a(2:4)=a(1:3); end',3,stmt_assignment)
        call cursor%advance(idx,r)
        call idx%statement_effects(4,r,w)
        call cursor%advance(idx,r)
        found=.false.
        do j=1,r%count
            if (r%events(j)%operation==effect_read.and.cursor%previous(j)==3) found=.true.
        end do
        call report('overlap-read',found,.true.)
    end subroutine

    subroutine pointer_assignments()
        type(type_fact) :: lhs,rhs
        type(reference_binding) :: a,b
        type(header_spec) :: h
        type(flow_cursor) :: cursor
        integer :: j
        character(*), parameter :: vector='program p; integer,pointer::q(:); integer,target::a(4); '
        call inspect(vector//'q=>a; end',4,stmt_assignment)
        if (.not.checked(assignment_unchecked,0)) error stop 'pointer assignment is R1034'
        if (regions%count/=2) error stop 'pointer regions'
        call report('pointer-roles',regions%items(1)%role==role_pointer.and.regions%items(2)%role==role_target,.true.)
        call operand(1,lhs,a)
        call operand(2,rhs,b)
        call report('pointer-attribute',iand(a%attributes,is_pointer)/=0.and.iand(b%attributes,is_target)/=0,.true.)
        call report('pointer-association',has(effect_associate,'q').and.has(effect_target,'a').and. &
            .not.has(effect_define,'a'),.true.)
        call inspect(vector//'q=>null(); end',4,stmt_assignment)
        call report('null-target',has(effect_disassociate,'q').and..not.has(effect_associate,'q'),.true.)
        call inspect('program p; integer,pointer::q; real,target::a; q=>a; end',4,stmt_assignment)
        call operand(1,lhs,a)
        call operand(2,rhs,b)
        call report('pointer-types',lhs%category==whole.and.rhs%category==floating,.true.)
        call inspect('subroutine s(a); class(*),target::a; class(*),pointer::q; q=>a; end',4,stmt_assignment)
        call operand(1,lhs,a)
        call operand(2,rhs,b)
        call report('unlimited-pointer',iand(a%attributes,is_unlimited)/=0.and.iand(b%attributes,is_unlimited)/=0,.true.)
        call inspect('program p; integer,pointer::q; integer,target::a(2); q=>a; end',4,stmt_assignment)
        call operand(1,lhs,a)
        call operand(2,rhs,b)
        call report('pointer-ranks',lhs%rank==0.and.rhs%rank==1,.true.)
        call inspect(vector//'q(0:)=>a; end',4,stmt_assignment)
        call report('bounds-binding',preliminary(1)==data_binding,.true.)
        call idx%form(4,form_detail)
        if (form_detail%rule/=1034.or.form_detail%count<2) error stop 'pointer bounds form'
        call report('pointer-bounds',form_detail%complete.and.form_detail%parts(2)%rule==1036,.true.)
        call inspect('program p; integer,pointer::q(:,:); integer,target::a(6); q(1:2,1:3)=>a; end',4,stmt_assignment)
        call idx%form(4,form_detail)
        call report('pointer-remap',form_detail%complete.and.count(form_detail%parts(:form_detail%count)%rule==1037)==2,.true.)
        call inspect(vector//'integer x; a=1; q(1:2)=>a; q=2; x=a(4); end',6,stmt_assignment)
        call cursor%advance(idx,r)
        do j=7,8
            call idx%statement_effects(j,r,w)
            call cursor%advance(idx,r)
        end do
        if (.not.has(effect_read,'a')) error stop 'remap read'
        call report('remap-limit',.not.any(cursor%previous(:r%count)==7),.true.)
        call inspect('subroutine s(lo,hi,a); integer lo(2),hi(2); integer,target::a(6); integer,pointer::q(:,:); '// &
            'q(lo:hi)=>a; end',5,stmt_assignment)
        call operand(1,lhs,a)
        call report('vector-remap',count(facts(:tree%count)%rank==1.and.tree%nodes(:tree%count)%kind==name_node)==2,.true.)
        call inspect('subroutine s(lo,a); integer lo(2); integer,target::a(2,3); integer,pointer::q(:,:); '// &
            'q(lo:)=>a; end',5,stmt_assignment)
        call operand(1,lhs,a)
        call report('vector-lower',count(facts(:tree%count)%rank==1.and.tree%nodes(:tree%count)%kind==name_node)==1,.true.)
        call inspect('program p; type t; integer,pointer::v; end type; type(t) x; integer,target::a; '// &
            'x%v=>a; end',7,stmt_assignment)
        call operand(1,lhs,a)
        call report('component-base',tree%nodes(tree%root)%kind==component_node.and. &
            facts(tree%nodes(tree%root)%child)%rank==0,.true.)
        call report('pointer-component',iand(a%attributes,is_pointer)/=0,.true.)
        call inspect(vector//'q=>a([1,3]); end',4,stmt_assignment)
        call report('target-binding',preliminary(2)==data_binding,.true.)
        found=.false.
        do j=1,r%nselections
            if (r%selections(j)%kind==select_vector) found=.true.
        end do
        call report('vector-target',found,.true.)
        call inspect('program p; integer,pointer::q; integer,target::a[*]; q=>a[1]; end',4,stmt_assignment)
        call report('coindexed-target',any(r%subjects(:r%nsubjects)%image/=0),.true.)
        call inspect('program p; type t; integer,pointer::v; end type; type(t) x[*]; integer,target::a; '// &
            'x[1]%v=>a; end',7,stmt_assignment)
        call report('coindexed-pointer',any(r%subjects(:r%nsubjects)%image/=0),.true.)
        call inspect('program p; integer,pointer::q; integer,target,volatile::a[*]; q=>a; end',4,stmt_assignment)
        if (.not.allocated(idx%items(2)%decl).or..not.allocated(idx%items(3)%decl)) error stop 'volatile declarations'
        call report('volatile-target',idx%items(3)%decl%has(attr_volatile).and..not.idx%items(2)%decl%has(attr_volatile),.true.)
        call inspect('program p; procedure(f),pointer::q; q=>f; contains; subroutine f; end subroutine; end',3,stmt_assignment)
        call operand(1,lhs,a)
        call report('procedure-pointer',iand(a%attributes,is_procedure)/=0.and.iand(a%attributes,is_pointer)/=0,.true.)
        call report('procedure-target',has(effect_target,'f').and..not.has(effect_invoke,'f'),.true.)
        call inspect('program p; type t; procedure(f),pointer,nopass::q; end type; type(t) x; '// &
            'x%q=>f; contains; subroutine f; end subroutine; end',6,stmt_assignment)
        call operand(1,lhs,a)
        call report('procedure-base',tree%nodes(tree%root)%kind==component_node.and. &
            facts(tree%nodes(tree%root)%child)%rank==0,.true.)
        call report('procedure-component',iand(a%attributes,is_procedure)/=0.and.iand(a%attributes,is_pointer)/=0,.true.)
        call inspect('program p; procedure(f),pointer::q; q=>get(); contains; function get() result(ptr); '// &
            'procedure(f),pointer::ptr; ptr=>f; end function; subroutine f; end subroutine; end',3,stmt_assignment)
        call report('factory-binding',preliminary(2)==procedure_binding,.true.)
        call operand(2,rhs,b)
        if (b%local_function/=5) error stop 'procedure pointer factory identity'
        call report('procedure-result',iand(b%attributes,is_procedure)/=0.and.iand(b%attributes,is_pointer)/=0,.true.)
        call linked_factory()
        call inspect('program p; procedure(),pointer::q; q=>f; contains; elemental subroutine f(n); '// &
            'integer,intent(in)::n; end subroutine; end',3,stmt_assignment)
        call idx%header(5,h)
        call report('elemental-header',h%elemental,.true.)
    end subroutine

    subroutine linked_factory()
        type(analysis_set), target :: project
        type(analysis_file), target :: provider
        type(type_fact) :: f
        type(reference_binding) :: b
        logical :: ok
        call project%reserve(2)
        call provider%load_string('producer.f90','module producer; contains; subroutine f; end subroutine; '// &
            'function get() result(ptr); procedure(f),pointer::ptr; ptr=>f; end function; end module',ok)
        if (.not.ok) error stop 'factory source'
        call project%capture(2,provider,ok,types=.true.,operands=.false.)
        if (.not.ok) error stop 'factory capture'
        call file%load_string('consumer.f90','program p; use producer,only:f,make=>get; '// &
            'procedure(f),pointer::q; q=>make(); end',ok)
        if (.not.ok) error stop 'consumer source'
        call project%capture(1,file,ok,types=.true.,operands=.false.)
        if (.not.ok) error stop 'consumer capture'
        call project%link(.true.,ok)
        if (.not.ok) error stop 'factory link'
        call project%select_file(1,file,ok)
        if (.not.ok) error stop 'consumer view'
        call idx%build(file,lookup=project%imports)
        call idx%regions(4,regions,access=.true.)
        call idx%statement_effects(4,r,w)
        call operand(2,f,b)
        if (b%project_function==0.or.iand(b%attributes,is_procedure)==0.or.iand(b%attributes,is_pointer)==0) &
            error stop 'linked procedure pointer result'
    end subroutine

    subroutine controlled_assignments()
        type(type_fact) :: f
        type(reference_binding) :: b
        integer :: j
        logical :: masked_lhs,unmasked_rhs
        character(*), parameter :: arrays='subroutine s(a,b,m); integer a(2),b(2); logical m(2); '
        call inspect(arrays//'where(m) a=b; end',4,stmt_where_stmt)
        if (r%ncontrols/=1) error stop 'WHERE control'
        call report('where-mask',r%controls(1)%kind==mask_true.and.event_mask(effect_define,'a')==1.and. &
            event_mask(effect_read,'b')==1.and.event_mask(effect_read,'m')==0,.true.)
        call inspect(arrays//'where(m) a=abs(b); end',4,stmt_where_stmt)
        call report('where-elemental',event_mask(effect_invoke,'abs')==1.and.event_mask(effect_read,'b')==1,.true.)
        call inspect(arrays//'where(m) a=sum(b); end',4,stmt_where_stmt)
        masked_lhs=event_mask(effect_define,'a')==1
        unmasked_rhs=event_mask(effect_read,'b')==0.and.event_mask(effect_invoke,'sum')==0
        call report('where-reduction',masked_lhs.and.unmasked_rhs, &
            contrary=event_mask(effect_read,'b')==1.or.event_mask(effect_invoke,'sum')==1)
        call inspect(arrays//'where(m) a=sum(abs(b)); end',4,stmt_where_stmt)
        call report('where-nested',event_mask(effect_invoke,'abs')==0.and.event_mask(effect_read,'b')==0, &
            contrary=event_mask(effect_invoke,'abs')==1.or.event_mask(effect_read,'b')==1)
        call inspect(arrays//'where(m) a=[b(2),b(1)]; end',4,stmt_where_stmt)
        call report('where-constructor',event_mask(effect_read,'b',2)==0,contrary=event_mask(effect_read,'b')==1)
        call inspect('program p; integer a(2); where(.true.) a=0; end',3,stmt_where_stmt)
        call operand(1,f,b)
        call idx%requirement(3,regions%items(1),requirement)
        call report('scalar-mask',requirement%compare(f)=='conflict',.true.)
        if (.not.checked(assignment_invalid,assignment_rank)) error stop 'scalar WHERE mask'
        call inspect('program p; integer a(2); logical m(3); where(m) a=0; end',4,stmt_where_stmt)
        if (.not.checked(assignment_invalid,assignment_shape)) error stop 'nonconforming WHERE mask'
        call inspect(arrays//'w: where(m); a=b; end where W; end',6,stmt_end_construct)
        call idx%form(6,form_detail)
        if (form_detail%link%opening/=4.or..not.form_detail%link%matches) error stop 'matching WHERE name'
        call inspect(arrays//'w: where(m); a=b; end where other; end',6,stmt_end_construct)
        call idx%form(6,form_detail)
        call report('where-name',form_detail%link%opening==4.and..not.form_detail%link%matches,.true.)
        call inspect(arrays//'go to 10; where(m); 10 a=b; end where; end',6,stmt_assignment)
        call report('where-label',idx%items(6)%parent==5.and.idx%items(6)%code>idx%context%stmt(6)+1,.true.)
        call inspect('module m; type t; integer n; end type; interface assignment(=); module procedure put; '// &
            'end interface; contains; subroutine run(x,mask); type(t) x(2); logical mask(2); where(mask) x=1; '// &
            'end subroutine; elemental subroutine put(x,n); type(t),intent(out)::x; integer,intent(in)::n; '// &
            'x%n=n; end subroutine; end module',12,stmt_where_stmt)
        call report('where-dispatch',has(effect_invoke,'put',evidence=evidence_implicit).and. &
            event_mask(effect_invoke,'put')==1,.true.,gap_implicit)
        if (.not.checked(assignment_valid,0)) error stop 'elemental defined assignment'
        call inspect('module m; type t; integer n; end type; interface assignment(=); module procedure put; '// &
            'end interface; contains; subroutine run(x,mask); type(t) x(2); logical mask(2); where(mask) x=1; '// &
            'end subroutine; subroutine put(x,n); type(t),intent(out)::x(2); integer,intent(in)::n; '// &
            'x%n=n; end subroutine; end module',12,stmt_where_stmt)
        call report('assignment-elemental',checked(assignment_invalid,assignment_elemental),.true.)
        call inspect(arrays//'f: forall(i=1:2); a(i)=i; end forall F; end',6,stmt_end_construct)
        call idx%form(6,form_detail)
        if (form_detail%link%opening/=4.or..not.form_detail%link%matches) error stop 'matching FORALL name'
        call inspect(arrays//'f: forall(i=1:2); a(i)=i; end forall other; end',6,stmt_end_construct)
        call idx%form(6,form_detail)
        call report('forall-name',form_detail%link%opening==4.and..not.form_detail%link%matches,.true.)
        call inspect(arrays//'go to 10; forall(i=1:2); 10 a(i)=i; end forall; end',6,stmt_assignment)
        call report('forall-label',idx%items(6)%parent==5.and.idx%items(6)%code>idx%context%stmt(6)+1,.true.)
        call inspect('program p; forall(i=1:2); i=0; end forall; end',3,stmt_assignment)
        call operand(1,f,b)
        call report('forall-destination',f%index_token/=0.or.f%associate_token/=0,.true.)
        call inspect('program p; integer a(2); forall(i=1:2); a(i)=f(i); end forall; contains; '// &
            'integer function f(n); integer n; f=n; end function; end',4,stmt_assignment)
        call operand(2,f,b)
        call report('forall-procedure',b%local_function==7.and.has(effect_invoke,'f'),.true.)
        call inspect('program p; integer a(2); forall(i=1:2) a(i)=i; end',3,stmt_forall_stmt)
        call report('forall-action',idx%items(3)%action_kind==stmt_assignment.and.has(effect_define,'a'),.true.)
        found=.false.
        do j=1,regions%count
            call operand(j,f,b)
            if (f%index_token/=0.or.f%associate_token/=0) found=.true.
        end do
        call report('forall-index',found,.true.)
    end subroutine

    ! Only used with a single WHERE and no enclosing control constructs.
    ! Return -1 for absent evidence, 0 for unmasked, 1 if any use is masked.
    integer function event_mask(operation,name,minimum) result(mask)
        integer, intent(in) :: operation
        character(*), intent(in) :: name
        integer, optional, intent(in) :: minimum
        integer :: j,n
        n=0
        mask=-1
        do j=1,r%count
            associate(e=>r%events(j))
                if (e%operation/=operation.or.e%subject==0) cycle
                if (idx%spelling(r%subjects(e%subject)%token)/=name) cycle
                n=n+1
                mask=max(mask,merge(1,0,e%masked.or.e%depth>0))
            end associate
        end do
        if (present(minimum)) then
            if (n<minimum) mask=-1
        end if
    end function

    ! Clause 8: compare source evidence with what a later use actually sees.
    subroutine declaration_review()
        use flint_statements, only: stmt_declaration, stmt_data, stmt_parameter
        use flint_semantics, only: procedure_interface, intent_inout, attribute_info, attr_save, attr_dimension
        use declarations, only: attr_pointer, attr_target
        use declared_types, only: is_constant, is_optional, is_assumed_shape
        use flint_roles, only: role_initializer, role_data_repeat, role_parameter, role_bind_name
        type(type_fact) :: f
        type(reference_binding) :: b
        type(attribute_info) :: a
        type(procedure_interface), pointer :: sig
        integer :: j

        call inspect('program p; real, target :: a(2),b(3,4); end',2,stmt_declaration)
        call idx%form(2,form_detail)
        call report('decl-list',form_detail%complete.and.form_detail%rule==801.and.idx%entity_count(2)==2.and. &
            idx%items(2)%decl%has(attr_target),.true.)
        call inspect('program p; character(3) :: x,y*5; x=y; end',3,stmt_assignment)
        call operand(1,f,b)
        if (f%char_length/=3) error stop 'declaration length'
        call operand(2,f,b)
        call report('decl-length',f%char_length==5,contrary=f%char_length>=0)
        call inspect("module m; use iso_c_binding; integer(c_int),bind(c,name='var')::x; end module",3,stmt_declaration)
        found=.false.
        do j=1,regions%count
            if (regions%items(j)%role/=role_bind_name) cycle
            call idx%requirement(3,regions%items(j),requirement)
            found=requirement%constant.and.requirement%default_kind.and.requirement%rule==1031
        end do
        call report('decl-bind-name',found)
        call inspect('program p; integer,save,save::x; end',2,stmt_declaration)
        call report('decl-duplicate',size(idx%items(2)%decl%attributes)==2)
        a=idx%attributes(2,1)
        call report('attr-inline',a%violates(801).and.a%violates(815).and.a%first(attr_save)>0.and. &
            a%repeated(attr_save)>a%first(attr_save))
        call inspect('program p; integer,pointer,target::x; end',2,stmt_declaration)
        call report('decl-incompatible',idx%items(2)%decl%has(attr_pointer).and.idx%items(2)%decl%has(attr_target))
        call inspect('program p; integer,target::x; target x; x=1; end',4,stmt_assignment)
        call idx%form(3,form_detail)
        call report('decl-duplicate-separate',idx%items(2)%decl%has(attr_target).and.form_detail%complete.and. &
            form_detail%rule==862)
        a=idx%attributes(2,1)
        call report('attr-separate',a%violates(815).and..not.a%violates(801).and. &
            a%repeated(attr_target)==idx%items(3)%code+1)
        call inspect('subroutine s; target :: A; integer,target :: a,b; end',3,stmt_declaration)
        a=idx%attributes(3,1)
        if (.not.a%violates(815).or.a%first(attr_target)/=idx%items(2)%code+2) error stop 'earlier attribute'
        a=idx%attributes(3,2)
        if (a%violates(815).or.a%repeated(attr_target)/=0) error stop 'sibling attribute'
        call inspect('program p; integer,dimension(3)::x(4),y; end',2,stmt_declaration)
        a=idx%attributes(2,1)
        call report('attr-override',a%first(attr_dimension)==a%name+1.and..not.a%violates(815))
        call inspect('program p; integer x,y; pointer x; target x,y; end',2,stmt_declaration)
        a=idx%attributes(2,1)
        call report('attr-pointer',a%violates(854))
        call report('attr-target',a%violates(866))
        a=idx%attributes(2,2)
        if (a%violates(854).or.a%violates(866)) error stop 'sibling pointer'
        call inspect('subroutine s(x); integer :: x=1; save x; end',2,stmt_declaration)
        a=idx%attributes(2,1)
        call report('attr-dummy',a%dummy>0.and.a%violates(808))
        call report('attr-save-dummy',a%dummy>0.and.a%violates(862))
        call inspect('function f(x) result(y); integer x,y; save y; end',2,stmt_declaration)
        a=idx%attributes(2,2)
        call report('attr-result',a%result_name>0.and.a%dummy==0.and.a%violates(862))
        call inspect('subroutine s; integer,parameter::n=1,m; end',2,stmt_declaration)
        a=idx%attributes(2,1)
        if (a%saved.or.a%violates(807)) error stop 'parameter initialization'
        a=idx%attributes(2,2)
        call report('attr-param-init',a%violates(807))
        call inspect('subroutine s; integer :: x=1; pointer x; end',2,stmt_declaration)
        a=idx%attributes(2,1)
        call report('attr-init-op',a%violates(811))
        call inspect('subroutine s; integer :: x=1,y; save x; end',2,stmt_declaration)
        a=idx%attributes(2,1)
        call report('attr-confirm',a%saved.and.a%initializer>0.and.a%first(attr_save)>0.and..not.a%violates(815))
        a=idx%attributes(2,2)
        if (a%saved.or.a%initializer/=0) error stop 'initializer spread to sibling'
        call inspect('module m; integer x; end module',2,stmt_declaration)
        a=idx%attributes(2,1)
        call report('attr-module',a%saved.and.a%scope_save.and.a%first(attr_save)==0)
        call inspect('subroutine s; save; integer x,y; save x; end',3,stmt_declaration)
        a=idx%attributes(3,2)
        call report('attr-save-all',a%save_all==idx%items(2)%code.and.a%violates(893))
        call inspect('program p; integer,pointer::x=>null(); end',2,stmt_declaration)
        call idx%form(2,form_detail)
        call report('decl-null',form_detail%complete.and.any(form_detail%parts(:form_detail%count)%rule==806))
        call inspect('program p; integer,parameter::n=3; end',2,stmt_declaration)
        call idx%requirement(2,regions%items(1),requirement)
        call report('decl-init',regions%items(1)%role==role_initializer.and.requirement%constant,.true.)
        call inspect('program p; integer n; parameter(n=3); n=2; end',4,stmt_assignment)
        call operand(1,f,b)
        verdict=idx%assignment(4)
        call report('decl-parameter',iand(b%attributes,is_constant)/=0.and.verdict%status==assignment_invalid.and. &
            verdict%reason==assignment_destination)
        call inspect('program p; integer n; parameter(n=3); end',3,stmt_parameter)
        call idx%requirement(3,regions%items(1),requirement)
        call report('decl-param-expr',regions%items(1)%role==role_parameter.and.requirement%constant)
        call inspect('program p; integer a(2); data a/2*0/; end',3,stmt_data)
        found=.false.
        do j=1,regions%count
            if (regions%items(j)%role/=role_data_repeat) cycle
            call idx%requirement(3,regions%items(j),requirement)
            found=requirement%constant.and.requirement%rule==847
        end do
        call report('decl-data-repeat',found)

        call inspect('program p; real,pointer::a(:); a=1; end',3,stmt_assignment)
        call operand(1,f,b)
        if (f%rank/=1.or.iand(b%attributes,is_pointer)==0) error stop 'inline pointer'
        call inspect('program p; pointer a(:); real a; a=1; end',4,stmt_assignment)
        call operand(1,f,b)
        call report('decl-pointer',f%rank==1.and.f%category==floating.and.iand(b%attributes,is_pointer)/=0.and. &
            iand(b%attributes,is_assumed_shape)==0)
        call inspect('program p; integer a; allocatable a(:); a=[1,2]; end',4,stmt_assignment)
        call operand(1,f,b)
        call report('decl-allocatable',f%rank==1.and.iand(b%attributes,is_allocatable)/=0.and.has(effect_allocate,'a'))
        call inspect('program p; integer a,b; target a; b=a; end',4,stmt_assignment)
        call operand(1,f,b)
        if (iand(b%attributes,is_target)/=0) error stop 'target leaked to sibling'
        call operand(2,f,b)
        call report('decl-target',iand(b%attributes,is_target)/=0)
        call inspect('subroutine s(a); integer a; intent(in) a; a=1; end',4,stmt_assignment)
        call report('decl-input',checked(assignment_invalid,assignment_destination))
        call inspect('subroutine s(a); integer,pointer,intent(in)::a; a=1; end',3,stmt_assignment)
        call report('decl-input-target',checked(assignment_valid,0))
        call inspect('program p; integer a(2); call s(a); contains; subroutine s(x,y); integer x(:),y; '// &
            'contiguous x; intent(in out) x; optional y; value y; end subroutine; end',3,stmt_call)
        call_ref=idx%call_binding(3)
        sig=>idx%signature(call_ref)
        if (.not.associated(sig)) error stop 'declaration review interface'
        call report('decl-contiguous',sig%dummy(1)%contiguous.and.sig%dummy(1)%assumed_shape.and. &
            sig%dummy(1)%intent==intent_inout.and..not.sig%dummy(2)%contiguous)
        call report('decl-optional',iand(sig%dummy(2)%attributes,is_optional)/=0.and.sig%dummy(2)%value.and. &
            call_ref%argument_status==arguments_valid)
        call inspect('program p; integer,parameter::n(2)=[2,3]; integer a(2,3); call s(a); contains; '// &
            'subroutine s(x); dimension x(n); integer x; end subroutine; end',4,stmt_call)
        call_ref=idx%call_binding(4)
        sig=>idx%signature(call_ref)
        if (.not.associated(sig)) error stop 'vector bound interface'
        if (sig%dummy(1)%declared%rank/=2) error stop 'host vector dummy rank'
    end subroutine

    subroutine dimensions_review()
        use flint_semantics, only: array_info
        use flint_statements, only: stmt_declaration
        type(array_info) :: info
        type(type_fact) :: f
        type(reference_binding) :: b
        call inspect('program p; integer,parameter::n=3,m=2*n; real a(-1:n-1,0:m/2),b(4,4); a=b; end',4,stmt_assignment)
        info=idx%array(3,1)
        call report('extent-parameters',all(info%lower(:2)==[-1,0]).and.all(info%extent(:2)==4).and. &
            checked(assignment_valid,0))
        call inspect('subroutine s(n); integer n; integer a(n,3),b(n,4); a=b; end',4,stmt_assignment)
        call report('extent-partial',checked(assignment_invalid,assignment_shape))
        call inspect('program p; integer,parameter::n=3; integer a(n*n,2),b(9,2); a=b; end',4,stmt_assignment)
        if (.not.checked(assignment_valid,0)) error stop 'symbolic product'
        call inspect('program p; integer,parameter::n=3; real,allocatable,rank(n-1)::a; end',3,stmt_declaration)
        info=idx%array(3,1)
        call report('extent-rank-expression',info%rank==2.and.info%constraint==0)
        call inspect('program p; real,allocatable,rank(16)::a; end',2,stmt_declaration)
        info=idx%array(2,1)
        call report('extent-rank-range',info%constraint==863)
        call inspect('program p; real,rank(2)::a; end',2,stmt_declaration)
        info=idx%array(2,1)
        call report('extent-rank-role',info%constraint==864)
        call inspect('program p; real,rank(0)::a; end',2,stmt_declaration)
        info=idx%array(2,1)
        if (info%rank/=0.or.info%constraint/=864) error stop 'scalar rank clause role'
        call inspect('subroutine s(a); real,rank(0)::a; end',2,stmt_declaration)
        info=idx%array(2,1)
        if (info%rank/=0.or.info%constraint/=0) error stop 'scalar rank clause dummy'
        call inspect('program p; integer a(1,1,1,1,1,1,1,1,1,1,1,1,1,1); codimension a[2,*]; end',2,stmt_declaration)
        info=idx%array(2,1)
        call report('extent-corank',info%corank==2.and.info%constraint==822)
        call inspect('program p; real,allocatable::a(:)[*]; end',2,stmt_declaration)
        info=idx%array(2,1)
        call report('extent-alloc-co',info%constraint==827)
        call inspect('program p; integer a[:]; end',2,stmt_declaration)
        info=idx%array(2,1)
        call report('extent-fixed-co',info%constraint==828)
        call inspect('program p; integer a[2,*],b(2); b=lcobound(a); end',3,stmt_assignment)
        if (.not.checked(assignment_valid,0)) error stop 'scalar coarray lower cobounds'
        call inspect('program p; integer a(3)[2,*],b(2); b=ucobound(a); end',3,stmt_assignment)
        if (.not.checked(assignment_valid,0)) error stop 'upper cobounds use corank'
        call inspect('program p; integer a(3)[2,*],b(2); b=ubound(a); end',3,stmt_assignment)
        if (.not.checked(assignment_invalid,assignment_shape)) error stop 'upper bounds use rank'
        call inspect('subroutine s(a); real a(..)[*]; end',2,stmt_declaration)
        info=idx%array(2,1)
        call report('extent-assumed-co',info%constraint==839)
        call inspect('program p; integer a(1,1,1,1,1,1,1,1,1,1,1,1,1,1)[*]; end',2,stmt_declaration)
        info=idx%array(2,1)
        if (info%constraint/=0.or.info%rank+info%corank/=15) error stop 'maximum rank and corank'
        call inspect('program p; integer a([1,2]:[2,3,4]); end',2,stmt_declaration)
        info=idx%array(2,1)
        call report('extent-pair-size',info%constraint==832)
        call inspect('subroutine s(l,u); integer l(2),u(3); real a(l:u); end',3,stmt_declaration)
        info=idx%array(3,1)
        if (info%constraint/=832) error stop 'unequal vector lengths with runtime values'
        call inspect('program p; integer a(0:9,4),b(5,2); b=a(::2,4:1:-2); end',3,stmt_assignment)
        call operand(2,f,b)
        call report('section-stride',all(f%extent(:2)==[5,2]).and.checked(assignment_valid,0))
        call inspect('program p; integer a(10),b(0); b=a(::-1); end',3,stmt_assignment)
        call report('section-default',checked(assignment_valid,0))
        call inspect('program p; integer a(10),b(2); b=a(3:11:7); end',3,stmt_assignment)
        call report('section-stop',checked(assignment_valid,0))
        call inspect('program p; integer a(10),b(2); b=a(3:12:7); end',3,stmt_assignment)
        if (.not.checked(assignment_valid,0)) error stop 'unselected stop'
        call inspect('program p; integer a(10),b(2); b=a(3:11:8); end',3,stmt_assignment)
        call report('section-outside',checked(assignment_invalid,assignment_shape))
        call inspect('program p; integer a(10); a(1:3:0)=1; end',3,stmt_assignment)
        call report('section-zero',checked(assignment_invalid,assignment_shape))
        call inspect('program p; integer a(10,2),b(3); b=a([2,2,5],1); end',3,stmt_assignment)
        call report('section-indices',checked(assignment_valid,0))
        call inspect('program p; integer a(10); a([2,2,5])=1; end',3,stmt_assignment)
        call report('section-repeat',checked(assignment_invalid,assignment_destination))
        call inspect('program p; integer a(10); a([2,3,5])=1; end',3,stmt_assignment)
        if (.not.checked(assignment_valid,0)) error stop 'unique vector'
        call inspect('program p; integer a(10),b(2); b=a([2,11]); end',3,stmt_assignment)
        if (.not.checked(assignment_invalid,assignment_shape)) error stop 'outside vector index'
        call inspect('subroutine s(n); integer n,a(10),b(2); b=a(1:n:2); end',3,stmt_assignment)
        if (.not.checked(assignment_unknown,assignment_shape)) error stop 'runtime triplet'
        call inspect('program p; real a(2,3),b(2,3),c(3,2); c=abs(a+b*2); end',3,stmt_assignment)
        call report('shape-elemental',checked(assignment_invalid,assignment_shape))
        call inspect('program p; real a(2,3),b(3,2),c(2,3); c=a+b; end',3,stmt_assignment)
        call report('shape-operands',checked(assignment_invalid,assignment_shape))
        call inspect('program p; real a(2,3,4),b(2,4); b=sum(a,dim=2); end',3,stmt_assignment)
        call report('shape-reduction',checked(assignment_valid,0))
        call inspect('program p; integer a(6),b(2,3); b=reshape(a,[2,3]); end',3,stmt_assignment)
        call report('shape-reshape',checked(assignment_valid,0))
    end subroutine

    subroutine vector_review()
        use flint_semantics, only: arguments_invalid
        use argument_reasons, only: sequence_short
        use declared_types, only: is_assumed_shape
        type(type_fact) :: f
        type(reference_binding) :: b
        character(*), parameter :: pair='program p; integer,parameter::lo(2)=[0,-1],hi(2)=[1,1]; '
        character(*), parameter :: callee='contains; subroutine s(x); integer x(3); end subroutine; end'
        call inspect(pair//'integer a(lo:hi),b(2,3); a=b; end',4,stmt_assignment)
        call report('array-pair',checked(assignment_valid,0),.true.)
        call inspect(pair//'integer a(lo:hi),b(3,2); a=b; end',4,stmt_assignment)
        call report('array-order',checked(assignment_invalid,assignment_shape),.true.)
        call inspect(pair//'integer a(lo:1),b(2,3); a=b; end',4,stmt_assignment)
        call report('array-shared-upper',checked(assignment_valid,0),.true.)
        call inspect(pair//'integer a(0:hi),b(2,2); a=b; end',4,stmt_assignment)
        call report('array-shared-lower',checked(assignment_valid,0),.true.)
        call inspect('program p; integer a([1,4]:[3,2]),b(3,0); a=b; end',3,stmt_assignment)
        call report('array-empty-axis',checked(assignment_valid,0),.true.)
        call inspect('program p; integer,parameter::n(*)=[2,3]; integer a(n),b(2,3); a=b; end',4,stmt_assignment)
        call report('array-implied-bound',checked(assignment_valid,0),.true.)
        call inspect('program p; integer k; parameter(k=2); integer n(k); parameter(n=[2,3]); '// &
            'block; integer,parameter::k=3; integer a(n),b(2,3); a=b; end block; end',9,stmt_assignment)
        call report('array-host-size',checked(assignment_valid,0),.true.)
        call inspect('subroutine s(m); integer m; integer,parameter::hi(2)=[2,3]; integer a(m:hi),b(2,3); '// &
            'a=b; end',5,stmt_assignment)
        call report('array-runtime-lower',checked(assignment_unknown,assignment_shape),.true.)
        call inspect('program p; integer,parameter::lo(2)=[1,1],hi(3)=[2,3,4]; integer a(lo:hi); a=1; end',4,stmt_assignment)
        call operand(1,f,b)
        call report('array-unequal',f%rank<0,.true.)
        call inspect('subroutine s(x); integer,parameter::n=2; real,rank(n)::x; x=1; end',4,stmt_assignment)
        call operand(1,f,b)
        call report('array-named-rank',f%rank==2.and.iand(b%attributes,is_assumed_shape)/=0,.true.)
        call inspect('subroutine s(x); integer,parameter::lo(0)=[integer::]; real x(lo:); x=1; end',4,stmt_assignment)
        call operand(1,f,b)
        call report('array-empty-lower',f%rank==0.and.iand(b%attributes,is_assumed_shape)==0,.true.)
        call inspect(pair//'integer a(lo:hi); call s(a(1,0)); '//callee,4,stmt_call)
        b=idx%call_binding(4)
        call report('array-tail',b%argument_status==arguments_valid,.true.)
        call inspect('program p; integer a(6); call s(a(::2)); '//callee,3,stmt_call)
        b=idx%call_binding(3)
        if (b%argument_status/=arguments_valid) error stop 'strided actual size'
        call inspect('program p; integer a(6); call s(a(::3)); '//callee,3,stmt_call)
        b=idx%call_binding(3)
        if (b%argument_reason/=sequence_short) error stop 'short strided actual'
        call inspect('program p; integer a(6); call s(a(::0)); '//callee,3,stmt_call)
        b=idx%call_binding(3)
        if (b%argument_status/=arguments_invalid) error stop 'zero stride actual'
        call inspect(pair//'integer a(lo:hi); call s(a(0,1)); '//callee,4,stmt_call)
        b=idx%call_binding(4)
        call report('array-short',b%argument_status==arguments_invalid.and.b%argument_reason==sequence_short,.true.)
        call inspect(pair//'integer a(5); call s(a); contains; subroutine s(x); integer x(lo:hi); '// &
            'end subroutine; end',4,stmt_call)
        b=idx%call_binding(4)
        call report('array-dummy-size',b%argument_status==arguments_invalid.and.b%argument_reason==sequence_short,.true.)
    end subroutine

    subroutine shape_review()
        use flint_statements, only: stmt_declaration, stmt_codimension
        use flint_semantics, only: array_spec, coshape_spec
        use declarations, only: span
        use declared_types, only: is_assumed_rank, is_assumed_shape, is_constant
        type(type_fact) :: f
        type(reference_binding) :: b
        type(array_spec) :: spec
        type(coshape_spec) :: co
        type(span) :: bounds
        integer :: t
        call vector_review()
        call dimensions_review()
        call constant_review()
        call vector_values_review()
        call function_values_review()
        call provider_review()
        call inspect('program p; integer,dimension(4)::x,y(2,2); x=1; y=1; end',3,stmt_assignment)
        call operand(1,f,b)
        if (f%rank/=1) error stop 'shared dimension'
        call idx%regions(4,regions,access=.true.)
        call idx%statement_effects(4,r,w)
        call operand(1,f,b)
        call report('decl-override',f%rank==2,contrary=f%rank>=0)
        call inspect('program p; real,codimension[*]::x,y[2,*]; end',2,stmt_declaration)
        call idx%declarator(2,1,t,bounds,coshape=co)
        if (co%corank/=1) error stop 'shared codimension'
        call idx%declarator(2,2,t,bounds,coshape=co)
        call report('decl-co-override',co%complete.and.co%corank==2)
        call inspect('program p; integer a(1,1,1,1,1,1,1,1,1,1,1,1,1,1)[2,*]; end',2,stmt_declaration)
        call idx%declarator(2,1,t,bounds,coshape=co)
        call idx%shape(2,1,spec)
        if (.not.spec%complete.or..not.co%complete) error stop 'rank and corank syntax'
        call report('decl-rank-limit',size(spec%dims)==14.and.co%corank==2)
        call inspect('subroutine s(n); integer n; real a(0:n); end',3,stmt_declaration)
        call idx%shape(3,1,spec)
        if (.not.spec%complete.or.spec%rule/=815.or.regions%count/=2) error stop 'explicit bounds'
        call operand(2,f,b)
        call report('decl-bound',f%category==whole.and.f%rank==0.and.b%declaration_token/=0.and. &
            spec%dims(1)%upper%first==regions%items(2)%tokens%first)
        call inspect('program p; real a(.true.); end',2,stmt_declaration)
        call operand(1,f,b)
        call idx%requirement(2,regions%items(1),requirement)
        call report('decl-bound-type',requirement%compare(f)=='conflict')
        call inspect('program p; integer a(4:2),b(0); a=b; end',3,stmt_assignment)
        call report('decl-empty',checked(assignment_valid,0))
        call inspect('program p; integer a([2,3]); a=1; end',3,stmt_assignment)
        call operand(1,f,b)
        call report('decl-vector',f%rank==2,contrary=f%rank>=0)
        call inspect('program p; integer a([2,3]),b(2,3); a=b; end',3,stmt_assignment)
        if (.not.checked(assignment_valid,0)) error stop 'inline vector shape'
        call inspect('program p; integer,parameter::n(2)=[2,3]; integer a(n); a=1; end',4,stmt_assignment)
        call operand(1,f,b)
        call report('decl-vector-name',f%rank==2,.true.)
        call inspect('program p; integer,parameter::n(2)=[2,3]; integer a(n),b(2,3); a=b; end',4,stmt_assignment)
        verdict=idx%assignment(4)
        call report('decl-vector-copy',verdict%status==assignment_valid,.true.)
        call inspect('program p; integer,parameter::n(0:1)=[2,3]; integer a(n),b(3,2); a=b; end',4,stmt_assignment)
        if (.not.checked(assignment_invalid,assignment_shape)) error stop 'vector bound shape mismatch'
        call inspect('program p; integer,parameter::n(2)=[1+1,3]; integer a(n),b(2,3); a=b; end',4,stmt_assignment)
        if (.not.checked(assignment_valid,0)) error stop 'symbolic vector values'
        call inspect('program p; integer,parameter::n(0)=[integer::]; integer a(n); a=1; end',4,stmt_assignment)
        call operand(1,f,b)
        if (f%rank/=0) error stop 'empty bounds vector'
        call inspect('subroutine s(x); real,rank(0)::x; x=1; end',3,stmt_assignment)
        call operand(1,f,b)
        if (f%rank/=0.or.iand(b%attributes,is_assumed_shape)/=0) error stop 'scalar rank clause'
        call inspect('subroutine s(x); real x(0:,:); x=1; end',3,stmt_assignment)
        call operand(1,f,b)
        call report('decl-assumed',f%rank==2.and.iand(b%attributes,is_assumed_shape)/=0)
        call inspect('program p; integer,parameter::x(*)=[1,2]; integer y(2); y=x; end',4,stmt_assignment)
        call operand(2,f,b)
        call report('decl-implied',f%rank==1.and.iand(b%attributes,is_constant)/=0.and.iand(b%attributes,is_assumed_size)==0)
        call inspect('subroutine s(x); real x(..); integer n; n=rank(x); end',4,stmt_assignment)
        call operand(2,f,b)
        call report('decl-assumed-rank',any(iand(refs(:tree%count)%attributes,is_assumed_rank)/=0))
        call inspect('program p; real,allocatable,rank(2)::a; a=1; end',3,stmt_assignment)
        call operand(1,f,b)
        call report('decl-rank',f%rank==2.and.iand(b%attributes,is_assumed_shape)==0,.true.)
        call idx%regions(2,regions)
        if (regions%count/=1) error stop 'rank expression'
        call idx%requirement(2,regions%items(1),requirement)
        call report('decl-rank-expr',requirement%constant.and.requirement%rule==1032)
        call inspect('program p; real,allocatable::a(:)[:,:]; end',2,stmt_declaration)
        call idx%declarator(2,1,t,bounds,coshape=co)
        call idx%shape(2,1,spec)
        call report('decl-deferred',co%complete.and.co%deferred.and.co%corank==2.and.spec%rule==822)
        call inspect('program p; integer a(3)[0:2,*]; end',2,stmt_declaration)
        call idx%declarator(2,1,t,bounds,coshape=co)
        if (.not.co%complete.or.co%corank/=2) error stop 'explicit coshape'
        call report('decl-corank',.not.co%deferred.and.co%bounds(1)%lower%first/=0.and.co%bounds(2)%star/=0)
        call inspect('program p; integer a; codimension a[2,*]; end',3,stmt_codimension)
        call report('decl-codimension',regions%ncoshapes==1)
    end subroutine

    subroutine scope_review()
        use flint_statements, only: stmt_implicit
        use declared_types, only: unknown
        type(type_fact) :: f
        type(reference_binding) :: b
        call inspect('program p; implicit none(type,external); end',2,stmt_implicit)
        call idx%form(2,form_detail)
        call report('decl-none',form_detail%complete.and.count(form_detail%parts(:form_detail%count)%rule==869)==2)
        call inspect('program p; i=1; end',2,stmt_assignment)
        call operand(1,f,b)
        call report('decl-default',f%category==whole.and.f%rank==0,contrary=f%category/=unknown)
        call inspect('program p; implicit real(i-n); i=1; end',3,stmt_assignment)
        call idx%form(2,form_detail)
        call report('decl-letters',form_detail%complete.and.any(form_detail%parts(:form_detail%count)%rule==868))
        call operand(1,f,b)
        call report('decl-map',f%category==floating.and.f%rank==0,contrary=f%category/=unknown)
        call inspect('program p; implicit none(external); R=2; i=r; end',4,stmt_assignment)
        call operand(2,f,b)
        call report('implicit-external',f%category==floating.and.f%rank==0.and.b%declaration_token==0)
        call inspect('module m; implicit logical(a-c); contains; subroutine s; block; b=.true.; end block; '// &
            'end subroutine; end module',6,stmt_assignment)
        call operand(1,f,b)
        call report('implicit-host',f%category==boolean.and.f%rank==0)
        call inspect('program p; implicit none(type); i=1; end',3,stmt_assignment)
        call operand(1,f,b)
        if (f%category/=unknown) error stop 'NONE(TYPE) invented type'
        call inspect('program p; implicit integer(a-c),real(c-f); c=1; end',3,stmt_assignment)
        call operand(1,f,b)
        call report('implicit-overlap',f%category==unknown)
        call inspect('program p; implicit integer(z-a); x=1; end',3,stmt_assignment)
        call operand(1,f,b)
        call report('implicit-reversed',f%category==unknown)
        call inspect('program p; use absent; x=1; end',3,stmt_assignment)
        call operand(1,f,b)
        if (f%category/=unknown) error stop 'unavailable wildcard hidden by default type'
        call inspect('program p; use absent, only: i=>x; i=1; end',3,stmt_assignment)
        call operand(1,f,b)
        if (f%category/=unknown) error stop 'missing rename hidden by default type'
        call inspect('program p; implicit none; contains; subroutine s; implicit logical(a-b); a=.true.; i=2; '// &
            'end subroutine; end',6,stmt_assignment)
        call operand(1,f,b)
        if (f%category/=boolean) error stop 'local mapping override'
        call idx%statement_effects(7,r,w)
        call idx%regions(7,regions,access=.true.)
        call operand(1,f,b)
        if (f%category/=unknown) error stop 'host null mapping lost'
        call inspect('program p; implicit none; integer i; i=1; end',4,stmt_assignment)
        call operand(1,f,b)
        if (f%category/=whole) error stop 'explicit under implicit none'
        call inspect('program p; implicit none; i=1; end',3,stmt_assignment)
        call operand(1,f,b)
        if (f%category/=unknown) error stop 'implicit none invented type'
        call inspect('program p; integer i; block; real i; i=1; end block; end',5,stmt_assignment)
        call operand(1,f,b)
        call report('decl-shadow',f%category==floating.and.b%declaration_token==idx%items(4)%decl%entities(1)%tokens%first)
        call inspect('program p; integer i; block; import,only:i; i=1; end block; end',5,stmt_assignment)
        call operand(1,f,b)
        call report('decl-import',f%category==whole.and.b%declaration_token==idx%items(2)%decl%entities(1)%tokens%first)
        call inspect('program p; integer i; block; import,none; i=1; end block; end',5,stmt_assignment)
        call operand(1,f,b)
        call report('decl-no-host',b%declaration_token==0,contrary=b%declaration_token/=0)
    end subroutine

    subroutine storage_review()
        use flint_effects, only: effect_invalidate,effect_sync
        use flint_statements, only: stmt_declaration,stmt_return,stmt_end,stmt_cycle
        use flint_semantics, only: attribute_info,attr_save
        type(attribute_info) :: a
        type(type_fact) :: f
        type(reference_binding) :: b
        call inspect('program p; block; integer,allocatable::x,y; save x; allocate(x,y); end block; end',6,stmt_end_construct)
        call report('decl-save',has(effect_deallocate,'y',phase_termination).and..not.has(effect_deallocate,'x'))
        call inspect('program p; block; integer x; allocatable x; allocate(x); end block; end',6,stmt_end_construct)
        call report('decl-exit',has(effect_deallocate,'x',phase_termination),.true.)
        call inspect('module m; type t; integer n; contains; final :: finish; end type; contains; '// &
            'subroutine run; block; type(t) :: x=t(1), y; end block; end subroutine; '// &
            'subroutine finish(a); type(t) a; end subroutine; end module',11,stmt_end_construct)
        call report('decl-init-save',has(effect_finalize,'y').and..not.has(effect_finalize,'x'))
        call inspect('module m; type t; integer n; contains; final :: finish; end type; contains; '// &
            'subroutine run; block; type(t) :: x,y; data x%n /1/; end block; end subroutine; '// &
            'subroutine finish(a); type(t) a; end subroutine; end module',12,stmt_end_construct)
        a=idx%attributes(10,1)
        call report('attr-data',a%data_object>0.and.a%saved.and.has(effect_finalize,'y').and..not.has(effect_finalize,'x'))
        call inspect('subroutine s; integer,save::x; block; integer,allocatable::x; end block; end',5,stmt_end_construct)
        a=idx%attributes(4,1)
        call report('attr-local',.not.a%saved.and.has(effect_deallocate,'x'))
        call inspect('subroutine s(n); integer n; integer,save::x(0:n+1); end',3,stmt_declaration)
        a=idx%attributes(3,1)
        call report('auto-explicit',a%automatic.and.a%violates(814).and.a%violates(862).and..not.a%saved)
        call inspect('subroutine s(n); integer n; real x; dimension x(n:20); save x; end',3,stmt_declaration)
        a=idx%attributes(3,1)
        call report('auto-separate',a%automatic.and.a%violates(862).and..not.a%saved)
        call inspect('subroutine s(n); integer n; real :: x(n)=0; end',3,stmt_declaration)
        a=idx%attributes(3,1)
        call report('auto-implied',a%violates(814).and..not.a%violates(862).and..not.a%saved)
        call inspect('subroutine s(n,y); integer n; integer,parameter::k=3; save; '// &
            'real,dimension(n)::x,z(k+1),y; end',5,stmt_declaration)
        a=idx%attributes(5,1)
        call report('auto-blanket',a%automatic.and..not.a%saved.and..not.a%violates(814).and..not.a%violates(862))
        a=idx%attributes(5,2)
        if (.not.a%saved.or.a%automatic) error stop 'constant override of automatic shape'
        a=idx%attributes(5,3)
        if (a%automatic.or.a%saved.or.a%dummy==0) error stop 'explicit shape dummy'
        call inspect('subroutine s(n); integer n; save; character(len=n)::x,y*4; character::z*(n+1); end',4,stmt_declaration)
        a=idx%attributes(4,1)
        call report('auto-length',a%automatic.and..not.a%saved)
        a=idx%attributes(4,2)
        if (.not.a%saved.or.a%automatic) error stop 'length override'
        a=idx%attributes(5,1)
        if (.not.a%automatic.or.a%saved) error stop 'entity length'
        call inspect('subroutine s(n,a); integer n,a(:),b(3); save; real x(size(a)),y(kind(n)+size(b)),z(n:n); end', &
            4,stmt_declaration)
        a=idx%attributes(4,1)
        call report('auto-inquiry',a%automatic.and..not.a%saved)
        a=idx%attributes(4,2)
        call report('auto-fixed',a%automatic_known.and..not.a%automatic.and.a%saved)
        a=idx%attributes(4,3)
        if (.not.a%automatic.or.a%saved) error stop 'fixed extent with runtime bounds'
        call inspect('subroutine s(n,a,text); integer n,a(:,:); character(*) text; save; '// &
            'real x(max(1,size(a,dim=2)-abs(n))),y(min(2,kind(n))),z(len(text)); end',5,stmt_declaration)
        a=idx%attributes(5,1)
        call report('auto-nested',a%automatic.and..not.a%saved)
        a=idx%attributes(5,2)
        if (.not.a%saved.or.a%automatic) error stop 'nested constant property'
        a=idx%attributes(5,3)
        call report('auto-len',a%automatic.and..not.a%saved)
        call inspect('subroutine s(n); integer n; type box(length); integer,len::length; character(length)::v; '// &
            'end type; save; type(box(length=n)) :: x; end',8,stmt_declaration)
        a=idx%attributes(8,1)
        if (.not.a%automatic.or.a%saved) error stop 'runtime derived type parameter'
        call inspect('subroutine s(n); integer n; integer,external::kind; save; real x(kind(n)); end',5,stmt_declaration)
        a=idx%attributes(5,1)
        if (a%automatic_known.or.a%saved) error stop 'shadowed KIND inquiry'
        call inspect('subroutine s; use missing,only:n; save; real x(n); end',4,stmt_declaration)
        a=idx%attributes(4,1)
        call report('auto-unknown',.not.a%automatic_known.and..not.a%saved.and.a%incomplete.and..not.a%violates(814))
        call inspect('subroutine s(n); integer n; block; save; character(:),allocatable::text; '// &
            'real,allocatable::buffer(:); end block; end',7,stmt_end_construct)
        a=idx%attributes(5,1)
        if (.not.a%saved.or.a%automatic.or.has(effect_deallocate,'text')) error stop 'deferred length'
        a=idx%attributes(6,1)
        if (.not.a%saved.or.a%automatic.or.has(effect_deallocate,'buffer')) error stop 'deferred shape'
        call inspect('module m; type t; integer n; contains; final :: finish; end type; contains; '// &
            'subroutine run(n); integer n; block; save; type(t) :: x(n),y(2); end block; end subroutine; '// &
            'subroutine finish(a); type(t) a(:); end subroutine; end module',13,stmt_end_construct)
        call report('auto-cleanup',has(effect_finalize,'x',phase_termination).and..not.has(effect_finalize,'y'))
        call inspect('program p; integer a; common /buf/a(2); a(1)=1; end',4,stmt_assignment)
        call report('decl-common',preliminary(1)==data_binding)
        call operand(1,f,b)
        call report('decl-common-element',f%category==whole.and.f%rank==0.and.has(effect_define,'a'))
        call inspect('subroutine s; integer a,b,c,d,buf; save /BUF/; common /buf/a,b /other/c; common /buf/d; end', &
            2,stmt_declaration)
        a=idx%attributes(2,2)
        call report('common-save',a%common_object/=0.and.a%common_name/=0.and.a%common_save/=0.and.a%saved.and. &
            a%first(attr_save)==0.and..not.a%violates(862))
        a=idx%attributes(2,3)
        if (a%saved.or.a%common_save/=0) error stop 'SAVE spread to another common block'
        a=idx%attributes(2,4)
        call report('common-continued',a%saved.and.a%common_save/=0)
        a=idx%attributes(2,5)
        if (a%saved.or.a%common_object/=0) error stop 'block name became object'
        call inspect('subroutine s; integer x,y; common /buf/x; bind(c) :: /buf/; common //y; end',2,stmt_declaration)
        a=idx%attributes(2,1)
        call report('common-bind',a%saved.and.a%common_bind/=0.and.a%common_save==0)
        a=idx%attributes(2,2)
        call report('common-blank',a%blank_common.and..not.a%saved.and.a%common_name==0)
        call inspect('subroutine s; integer a,b; common a /buf/b; save; end',2,stmt_declaration)
        a=idx%attributes(2,2)
        if (.not.a%saved.or.a%violates(862)) error stop 'blanket SAVE of named common'
        call inspect('module m; integer a; common /buf/a; end module',2,stmt_declaration)
        a=idx%attributes(2,1)
        if (.not.a%scope_save.or..not.a%saved) error stop 'module common'
        call inspect('subroutine s; integer a,b; common /buf/a; common /buf/a,b; end',2,stmt_declaration)
        a=idx%attributes(2,1)
        call report('common-repeat',a%violates(8122))
        a=idx%attributes(2,2)
        if (a%violates(8122)) error stop 'repeated block name'
        call inspect('subroutine s; integer a(3),b,c,d; equivalence(a(1),b),(c,a(3)); save c; end',2,stmt_declaration)
        a=idx%attributes(2,2)
        call report('equiv-save',a%saved.and.a%equivalence_save/=0.and.a%first(attr_save)==0)
        a=idx%attributes(2,4)
        if (a%saved) error stop 'SAVE spread to unrelated object'
        call inspect('subroutine s; integer a,b,c; equivalence(a,b),(b,c); data a/1/; save c; end',2,stmt_declaration)
        a=idx%attributes(2,3)
        call report('equiv-confirm',a%saved.and.a%equivalence_save/=0.and.a%first(attr_save)/=0.and..not.a%violates(815))
        call inspect('subroutine s; integer a,b; equivalence(a,b); common /buf/a; save b; end',2,stmt_declaration)
        a=idx%attributes(2,2)
        call report('common-indirect',a%common_name/=0.and.a%common_object==0.and.a%violates(862).and..not.a%saved)
        call inspect('subroutine s; integer a,b; common /buf/a; equivalence(a,b); save /buf/; end',2,stmt_declaration)
        a=idx%attributes(2,2)
        if (.not.a%saved.or.a%common_save==0) error stop 'common extension'
        call inspect('subroutine s; integer a,b; common /buf/a /other/b; equivalence(a,b); save /buf/; end',2,stmt_declaration)
        a=idx%attributes(2,2)
        call report('common-conflict',a%incomplete.and..not.a%saved)
        call inspect('subroutine s(n); integer n,a(n); common /buf/a; end',2,stmt_declaration)
        a=idx%attributes(2,2)
        call report('common-auto',a%violates(8123))
        call inspect('subroutine s; integer,pointer,save::p; integer x; equivalence(p,x); end',2,stmt_declaration)
        a=idx%attributes(2,1)
        call report('equiv-pointer',a%violates(8110))
        a=idx%attributes(3,1)
        if (a%saved.or..not.a%incomplete) error stop 'invalid equivalence propagated SAVE'
        call inspect('subroutine s; integer,target::a; integer b; equivalence(a,b); end',2,stmt_declaration)
        a=idx%attributes(2,1)
        call report('equiv-target',a%violates(8112))
        call inspect('module m; integer,protected::a; common /buf/a; end module',2,stmt_declaration)
        a=idx%attributes(2,1)
        call report('common-protected',a%violates(858))
        call inspect('subroutine s; integer a,b,c,d,e; common /buf/a /other/b //c; save /buf/; equivalence(d,e); '// &
            'b=1; return; end',7,stmt_return)
        call report('common-return',has(effect_undefine,'b',phase_termination).and..not.has(effect_undefine,'a').and. &
            .not.has(effect_undefine,'c').and.iand(r%gaps,gap_alias)/=0)
        do i=1,r%count
            associate(event=>r%events(i))
                if (event%operation/=effect_undefine) cycle
                if (event%possible.neqv.(idx%spelling(r%subjects(event%subject)%token)=='b')) &
                    error stop 'common versus local exit certainty'
            end associate
        end do
        call idx%statement_effects(8,r,w)
        call report('equiv-exit',has(effect_undefine,'d',phase_termination).and.has(effect_undefine,'e',phase_termination))
        call inspect('subroutine s; integer a,b; equivalence(a,b); data b/1/; end',5,stmt_end)
        a=idx%attributes(2,1)
        if (.not.a%saved.or.has(effect_undefine,'a').or.has(effect_undefine,'b')) error stop 'DATA saved set'
        call inspect('subroutine s; integer a,b,c; common a; equivalence(a,b); common /buf/c; '// &
            'if (c>0) return; end',6,stmt_if_stmt)
        if (has(effect_undefine,'a').or.has(effect_undefine,'b')) error stop 'blank common extension'
        if (.not.has(effect_undefine,'c',phase_termination,evidence_implicit)) error stop 'conditional return'
        if (.not.has(effect_read,'c')) error stop 'missing RETURN condition'
        do i=1,r%count
            associate(event=>r%events(i))
                if (event%operation==effect_undefine.and.event%guard/=6) error stop 'unguarded return'
                if (event%operation==effect_read.and.event%guard/=0) error stop 'guarded condition'
            end associate
        end do
        call inspect('subroutine s; integer a,b,c; common /buf/a; equivalence(a,b); save /buf/; end; '// &
            'subroutine t; integer a,b,c; common /buf/a; equivalence(a,b); end',11,stmt_end)
        if (.not.has(effect_undefine,'b')) error stop 'cross-scope SAVE leak'
        call inspect('subroutine s(n,d); integer n,x,y; integer,allocatable::a(:),d(:); integer,pointer::p; '// &
            'save y; block; integer,allocatable::b; if(n>0) return; end block; end',8,stmt_if_stmt)
        call report('exit-blocks',has(effect_deallocate,'a',phase_termination).and.has(effect_deallocate,'b',phase_termination))
        call report('exit-locals',has(effect_undefine,'x').and..not.has(effect_undefine,'y').and. &
            .not.has(effect_undefine,'n').and..not.has(effect_deallocate,'d'))
        call report('exit-pointer',has(effect_invalidate,'p').and..not.has(effect_deallocate,'p'))
        call idx%statement_effects(10,r,w)
        if (has(effect_deallocate,'b').or..not.has(effect_deallocate,'a')) error stop 'procedural END scopes'
        call inspect('subroutine s; procedure(),pointer::p,q; save q; end',4,stmt_end)
        if (.not.has(effect_invalidate,'p').or.has(effect_invalidate,'q')) error stop 'procedure pointer lifetime'
        call inspect('subroutine s; real f,sin; external f; intrinsic sin; end',5,stmt_end)
        if (has(effect_undefine,'f').or.has(effect_undefine,'sin')) error stop 'procedure treated as a local variable'
        call inspect('subroutine s; outer: block; integer,allocatable::a; do; block; integer,allocatable::b; '// &
            'cycle; end block; end do; exit outer; end block outer; end',7,stmt_cycle)
        call report('exit-cycle',has(effect_deallocate,'b').and..not.has(effect_deallocate,'a'))
        call idx%statement_effects(10,r,w)
        call report('exit-named',has(effect_deallocate,'a').and..not.has(effect_deallocate,'b'))
        call inspect('subroutine s; integer,allocatable::a[:]; return; end',3,stmt_return)
        call report('exit-coarray',has(effect_sync,'a',phase_termination).and.has(effect_deallocate,'a'))
        call inspect('function f(n) result(y); integer n; integer,allocatable::x(:),y(:); end',4,stmt_end)
        call report('exit-result',has(effect_deallocate,'x').and..not.has(effect_deallocate,'y').and. &
            .not.has(effect_undefine,'y'))
        call inspect('module m; type t; integer n; contains; final :: finish; end type; contains; '// &
            'subroutine run(x); type(t) :: x,y,z; save z; end subroutine; '// &
            'subroutine finish(a); type(t) a; end subroutine; end module',11,stmt_end)
        call report('exit-final',has(effect_finalize,'y',phase_termination).and.has(effect_invoke,'finish').and. &
            .not.has(effect_finalize,'z').and..not.has(effect_finalize,'x'))
        call inspect('subroutine s; type inner; real,allocatable::values(:); end type; '// &
            'type outer; type(inner) data; real,pointer::p; end type; type(outer) a,b; save b; end',11,stmt_end)
        call report('exit-component',has(effect_deallocate,'a',phase_termination).and..not.has(effect_deallocate,'b'))
        do i=1,r%count
            if (r%events(i)%operation/=effect_deallocate) cycle
            associate(part=>r%subjects(r%events(i)%subject))
                if (part%last-part%first/=1) error stop 'nested cleanup path'
                if (idx%spelling(r%selections(part%first)%tokens%first)/='data'.or. &
                    idx%spelling(r%selections(part%last)%tokens%first)/='values') error stop 'nested cleanup component'
            end associate
        end do
        call inspect('program p; integer,allocatable::a; end program',3,stmt_end)
        if (has(effect_deallocate,'a')) error stop 'program termination cleanup'
        call inspect('program p; integer a(2); real x; equivalence(a(2),x); a(1)=1; a(2)=1; end',5,stmt_assignment)
        if (has(effect_undefine,'x')) error stop 'wrong overlay offset'
        call idx%statement_effects(6,r,w)
        call report('decl-offset',has(effect_undefine,'x'))
        call inspect('program p; integer a(0:1,3); real x,y; equivalence(a(1,2),x),(a(0,3),y); '// &
            'a(1,2)=3; a(0,3)=1; x=2.; end',5,stmt_assignment)
        call report('offset-order',has(effect_undefine,'x').and..not.has(effect_undefine,'y'))
        call idx%statement_effects(6,r,w)
        if (has(effect_undefine,'x').or..not.has(effect_undefine,'y')) error stop 'different array storage unit'
        call idx%statement_effects(7,r,w)
        call report('offset-reverse',has(effect_undefine,'a').and.r%nselections==2)
        if (r%nselections==2) then
            if (any(r%selections(:2)%bounds%lower/=[1,2])) error stop 'overlay selection'
        end if
        call inspect('program p; integer a(3),i; real x; equivalence(a(2),x); a(i)=1; end',5,stmt_assignment)
        call report('offset-runtime',.not.has(effect_undefine,'x').and.iand(r%gaps,gap_alias)/=0)
        call inspect('program p; integer a(3); real x; equivalence(a(2),x); a(1:2)=1; end',5,stmt_assignment)
        if (has(effect_undefine,'x')) error stop 'unmodeled selection treated as element'
        call inspect('program p; integer a(3); real x; equivalence(a(1),x); a(1)=1; end',5,stmt_assignment)
        if (.not.has(effect_undefine,'x')) error stop 'first storage unit'
    end subroutine

    subroutine constant_review()
        use flint_semantics, only: array_info,unknown_bound
        use flint_statements, only: stmt_declaration
        type(array_info) :: a
        type(type_fact) :: f
        type(reference_binding) :: b
        call inspect('program p; integer,parameter::k=3,n=2**k; real a(n+1),b(9); a=b; end',4,stmt_assignment)
        call report('constant-power',checked(assignment_valid,0))
        call inspect('program p; integer,parameter::k=-7,n=abs(k/2)+modulo(k,3); integer a(max(1,n)),b(5); a=b; end', &
            4,stmt_assignment)
        call report('constant-intrinsics',checked(assignment_valid,0))
        call inspect('program p; integer i; i=min(2**4,abs(-9))+mod(-7,3); end',3,stmt_assignment)
        call operand(2,f,b)
        call report('constant-expression',f%integer_value==8)
        call inspect('program p; integer,parameter::n=2; real a(0:n,4),b(size(a,dim=1),ubound(a,2)),c(3,4); '// &
            'b=c; end',4,stmt_assignment)
        call report('constant-dimension',checked(assignment_valid,0))
        call inspect('program p; integer a(2,3),b(size(a)),c(6); b=c; end',3,stmt_assignment)
        call report('constant-size',checked(assignment_valid,0))
        call inspect('program p; integer a(5:2),b; b=lbound(a,1)+ubound(a,1); end',3,stmt_assignment)
        call operand(2,f,b)
        call report('constant-empty',f%integer_value==1)
        call inspect('program p; integer a(size(a)); end',2,stmt_declaration)
        a=idx%array(2,1)
        if (a%extent(1)>=0) error stop 'cyclic specification'
        call inspect('subroutine s; integer,external::abs; integer a(abs(-3)),b(3); a=b; end',4,stmt_assignment)
        if (.not.checked(assignment_unknown,assignment_shape)) error stop 'shadowed intrinsic'
        call inspect('program p; integer,parameter::n=2**1000; end',2,stmt_declaration)
        a=idx%array(2,1)
        if (a%value(1)/=unknown_bound) error stop 'large power'
        call inspect('program p; integer,parameter::n=mod(2,0); end',2,stmt_declaration)
        a=idx%array(2,1)
        if (a%value(1)/=unknown_bound) error stop 'undefined remainder'
        call inspect('subroutine s(i); integer i,a(20),b(4); b=a(i-1:i+5:2); end',3,stmt_assignment)
        call report('section-relative',checked(assignment_valid,0))
        call inspect('subroutine s(i); integer i,a(20),b; b=size(a(i:i+6:2)); end',3,stmt_assignment)
        call operand(2,f,b)
        call report('section-relative-size',f%integer_value==4)
        call inspect('subroutine s(i); integer i,a(20),b(2); b=a(4+i:i:-2); end',3,stmt_assignment)
        call report('section-relative-reverse',checked(assignment_invalid,assignment_shape))
        call inspect('subroutine s(i); integer i,a(20),b(0); b=a(i+1:i); end',3,stmt_assignment)
        call report('section-relative-empty',checked(assignment_valid,0))
        call inspect('subroutine s(i,j); integer i,j,a(20),b(20); a(i:j:2)=b(i+1:j+1:2); end',3,stmt_assignment)
        call operand(2,f,b)
        call report('section-relative-pair',f%extent(1)<0.and.checked(assignment_valid,0))
        call inspect('subroutine s(i,j); integer i,j,a(20),b(20); a(i:j)=b(i:j+1); end',3,stmt_assignment)
        if (.not.checked(assignment_unknown,assignment_shape)) error stop 'possibly empty sections'
        call inspect('subroutine s(i,j); integer i,j,a(20),b(20); a(i:j)=b(j:i); end',3,stmt_assignment)
        if (.not.checked(assignment_unknown,assignment_shape)) error stop 'swapped section bounds'
        call inspect('subroutine s(i,j); integer i,j,a(20),b(20); a(i:j:2)=b(i:j:3); end',3,stmt_assignment)
        if (.not.checked(assignment_unknown,assignment_shape)) error stop 'unrelated section strides'
        call inspect('subroutine s(i,j); integer i,j,a(20),b(4); b=a(i:j+3); end',3,stmt_assignment)
        if (.not.checked(assignment_unknown,assignment_shape)) error stop 'unrelated endpoints'
        call inspect('subroutine s(i); integer i,a(20),b(4); volatile i; b=a(i:i+3); end',4,stmt_assignment)
        if (.not.checked(assignment_unknown,assignment_shape)) error stop 'volatile endpoints'
        call inspect('subroutine s(i); integer i,a(20),b(4); b=a(i:i+3:i); end',3,stmt_assignment)
        if (.not.checked(assignment_unknown,assignment_shape)) error stop 'variable stride'
    end subroutine

    subroutine vector_values_review()
        use flint_semantics, only: array_info,unknown_bound,arguments_invalid
        use flint_statements, only: stmt_declaration
        type(array_info) :: a
        type(type_fact) :: f
        type(reference_binding) :: b
        call inspect('program p; integer,parameter::v(0:2)=[2,4,6],n=v(0)+v(2); integer a(n),b(8); a=b; end', &
            4,stmt_assignment)
        call report('vector-element',checked(assignment_valid,0))
        call inspect('program p; integer,parameter::v(2)=[1,2],w(2)=v*2+1; integer a(w),b(3,5); a=b; end', &
            4,stmt_assignment)
        call report('vector-arithmetic',checked(assignment_valid,0))
        call inspect('program p; integer,parameter::v(*)=[(i**2,i=3,1,-1)]; integer a(v),b(9,4,1); a=b; end', &
            4,stmt_assignment)
        call report('vector-implied',checked(assignment_valid,0))
        call inspect('program p; integer,parameter::v(*)=[((10*i+j,j=1,2),i=1,2)]; end',2,stmt_declaration)
        a=idx%array(2,1)
        call report('vector-nested',a%count==4.and.all(a%value(:4)==[11,12,21,22]))
        call inspect('program p; integer,parameter::n=sum([(j,j=1,2)]),v(*)=[(n+i,i=1,2)]; end',2,stmt_declaration)
        a=idx%array(2,2)
        if (a%count/=2.or.any(a%value(:2)/=[4,5])) error stop 'initializer changed enclosing implied DO'
        call inspect('program p; integer,parameter::v(0:3)=[1,2,3,4],w(*)=[v(3:1:-2),v(0)]; end',2,stmt_declaration)
        a=idx%array(2,2)
        call report('vector-section',a%count==3.and.all(a%value(:3)==[4,2,1]))
        call inspect('program p; integer,parameter::v(3)=[1,2,3],n=sum(v+1)+product(v)+maxval(v)-minval(v); end', &
            2,stmt_declaration)
        a=idx%array(2,2)
        call report('vector-reduce',a%value(1)==17)
        call inspect('program p; integer,parameter::v(*)=max(2,abs([-1,-3,4])); end',2,stmt_declaration)
        a=idx%array(2,1)
        call report('vector-elemental',a%count==3.and.all(a%value(:3)==[2,3,4]))
        call inspect('program p; integer,parameter::v(3)=[1,2,3]; integer x; x=v(1)+sum(v(3:2:-1)); end',4,stmt_assignment)
        call operand(2,f,b)
        call report('vector-inquiry',f%integer_value==6)
        call inspect('program p; integer,parameter::v(2)=[2,3]; integer a(6),b(2,3); b=reshape(a,v); end',4,stmt_assignment)
        call report('vector-reshape',checked(assignment_valid,0))
        call inspect('program p; integer a(5),b(2,3); integer,parameter::v(2)=[2,3]; b=reshape(a,v); end',4,stmt_assignment)
        call operand(2,f,b)
        if (b%argument_status/=arguments_invalid) error stop 'short reshape with parameter shape'
        call inspect('program p; integer a(100),b(50); b=[(a(i),i=100,1,-2)]; end',3,stmt_assignment)
        call report('vector-trip-count',checked(assignment_valid,0))
        call inspect('program p; integer,parameter::v(2)=[1,2],n=v(3); end',2,stmt_declaration)
        a=idx%array(2,2)
        if (a%value(1)/=unknown_bound) error stop 'invalid constant subscript'
        call inspect('program p; integer,parameter::v(*)=[(i,i=1,4,0)]; end',2,stmt_declaration)
        a=idx%array(2,1)
        if (a%count>=0) error stop 'zero implied do step'
        call inspect('program p; integer a(2,3),b(7); b=[a,1]; end',3,stmt_assignment)
        call report('vector-flatten',checked(assignment_valid,0))
        call inspect('subroutine s(k); integer k,a(20),b(20); a(1:10:k)=b(2:11:k); end',3,stmt_assignment)
        call operand(2,f,b)
        call report('stride-common',f%extent(1)<0.and.checked(assignment_valid,0))
        call inspect('subroutine s(k); integer k,a(20),b(20); a(1:10:k+1)=b(2:11:k+1); end',3,stmt_assignment)
        call report('stride-offset',checked(assignment_valid,0))
        call inspect('subroutine s(i,k); integer i,k,a(20),b(1); b=a(i:i:k); end',3,stmt_assignment)
        call report('stride-singleton',checked(assignment_valid,0))
        call inspect('subroutine s(k,m); integer k,m,a(20),b(20); a(1:10:k)=b(2:11:m); end',3,stmt_assignment)
        if (.not.checked(assignment_unknown,assignment_shape)) error stop 'different stride variables'
        call inspect('subroutine s(k); integer k,a(20),b(20); volatile k; a(1:10:k)=b(2:11:k); end',4,stmt_assignment)
        if (.not.checked(assignment_unknown,assignment_shape)) error stop 'volatile stride'
    end subroutine

    subroutine function_values_review()
        use flint_semantics, only: array_info,unknown_bound
        type(analysis_set), target :: project
        type(analysis_file), target :: source
        type(array_info) :: a
        type(type_fact) :: f
        type(reference_binding) :: b
        logical :: ok
        character(*), parameter :: body='pure integer function width(n,pad) result(w); integer,intent(in)::n,pad; '// &
            'w=n+2*pad; end function; '
        call inspect('program p; integer x; x=width(pad=2,n=3); contains; '//body//'end',3,stmt_assignment)
        call operand(2,f,b)
        call report('pure-keywords',f%integer_value==7)
        call inspect('module m; contains; subroutine s; integer a(width(3,2)),b(7); a=b; end subroutine; '// &
            body//'end module',5,stmt_assignment)
        if (.not.checked(assignment_valid,0)) error stop 'later module specification function'
        call inspect('subroutine s; integer a(width(3,2)),b(7); a=b; contains; '//body//'end',3,stmt_assignment)
        if (.not.checked(assignment_unknown,assignment_shape)) error stop 'internal specification function'
        call inspect('program p; integer x; x=width(3,2); contains; '//body(6:)//'end',3,stmt_assignment)
        call operand(2,f,b)
        if (f%integer_value/=unknown_bound) error stop 'impure body evaluated'
        call inspect('program p; integer x; x=width(3,2); contains; pure integer function width(n,pad) result(w); '// &
            'integer,intent(in)::n,pad; w=n; w=w+pad; end function; end',3,stmt_assignment)
        call operand(2,f,b)
        if (f%integer_value/=unknown_bound) error stop 'multiple assignments evaluated'
        call project%reserve(2)
        call source%load_string('width.f90','module m; contains; '//body//'end module',ok)
        call project%capture(2,source,ok,types=.true.,operands=.false.)
        if (.not.ok) error stop 'function capture'
        call file%load_string('s.f90','subroutine s(n); use m,only:span=>width; integer n; integer a(span(3,2)),b(7); '// &
            'integer,parameter::bad=span(3,2); integer v(span(n,2)); a=b; end',ok)
        call project%capture(1,file,ok,types=.true.,operands=.false.)
        if (.not.ok) error stop 'function consumer'
        call project%link(.true.,ok)
        if (.not.ok) error stop 'function link'
        call project%select_file(1,file,ok)
        if (.not.ok) error stop 'function selection'
        call idx%build(file,lookup=project%imports)
        a=idx%array(4,1)
        call report('pure-specification',a%extent(1)==7)
        a=idx%array(5,1)
        call report('pure-constant',a%value(1)==unknown_bound)
        a=idx%array(6,1)
        if (a%extent(1)>=0) error stop 'runtime actual evaluated'
        verdict=idx%assignment(7)
        call report('pure-assignment',verdict%status==assignment_valid)
    end subroutine

    subroutine provider_review()
        type(analysis_set), target :: project
        type(analysis_file), target :: source
        logical :: ok
        call project%reserve(4)
        call source%load_string('mesh.f90','module mesh; use rows,only:r=>n; use cols,only:c=>n; '// &
            'use absent,only:other; integer,parameter::width=max(r,c)+1,sz(2)=[r,c],gap=r+other; '// &
            'integer grid(0:r-1,c),vec(width),matrix(sz); end module',ok)
        call project%capture(2,source,ok,types=.true.,operands=.false.)
        if (.not.ok) error stop 'mesh capture'
        call source%load_string('rows.f90','module rows; integer,parameter::n=2; end module',ok)
        call project%capture(3,source,ok,types=.true.,operands=.false.)
        if (.not.ok) error stop 'row capture'
        call source%load_string('cols.f90','module cols; integer,parameter::n=3; end module',ok)
        call project%capture(4,source,ok,types=.true.,operands=.false.)
        if (.not.ok) error stop 'column capture'
        call file%load_string('consumer.f90','program p; use mesh,only:w=>width,sz,grid,vec,gap,matrix; '// &
            'integer,parameter::r=8,c=9,other=2; integer a(w),b(2,3),x(sz),y(4),bad(3,2),z(gap); '// &
            'a=y; b=grid; x=b; y=vec; bad=grid; z=y; b=matrix; end',ok)
        call project%capture(1,file,ok,types=.true.,operands=.false.)
        if (.not.ok) error stop 'mesh consumer capture'
        call project%link(.true.,ok)
        if (.not.ok) error stop 'mesh link'
        call project%select_file(1,file,ok)
        if (.not.ok) error stop 'mesh selection'
        call idx%build(file,lookup=project%imports)
        verdict=idx%assignment(5)
        call report('provider-constant',verdict%status==assignment_valid)
        verdict=idx%assignment(6)
        call report('provider-grid',verdict%status==assignment_valid)
        verdict=idx%assignment(7)
        call report('provider-vector',verdict%status==assignment_valid)
        verdict=idx%assignment(8)
        call report('provider-chain',verdict%status==assignment_valid)
        verdict=idx%assignment(9)
        call report('provider-mismatch',verdict%status==assignment_invalid.and.verdict%reason==assignment_shape)
        verdict=idx%assignment(10)
        call report('provider-unavailable',verdict%status==assignment_unknown.and.verdict%reason==assignment_shape)
        verdict=idx%assignment(11)
        if (verdict%status/=assignment_valid) error stop 'provider vector shape'
    end subroutine

    subroutine linked_declarations()
        use declared_types, only: is_constant
        type(analysis_set), target :: project
        type(analysis_file), target :: provider
        type(type_fact) :: f
        type(reference_binding) :: b
        logical :: ok
        call project%reserve(2)
        call provider%load_string('m.f90','module m; integer,protected::x; integer y; integer a,n,t; '// &
            'allocatable a(:); parameter(n=2); target t; integer,allocatable::b(:); integer,parameter::k=2; '// &
            'integer,target::u; protected q; integer q; integer,parameter::dims(2)=[2,3]; '// &
            'dimension matrix(dims); integer matrix; contains; subroutine update; q=1; end subroutine; end module',ok)
        if (.not.ok) error stop 'protected source'
        call project%capture(2,provider,ok,types=.true.,operands=.false.)
        if (.not.ok) error stop 'protected capture'
        call file%load_string('p.f90','program p; use m,only:z=>x,y,a,b,n,k,t,u,q,matrix,sz=>dims; y=z; z=1; '// &
            'b=[1,2]; a=[1,2]; y=k; y=n; y=u; y=t; n=1; q=2; matrix=1; block; '// &
            'integer v(sz),w(n,k+1),bad(3,2); v=matrix; w=v; bad=matrix; end block; end',ok)
        if (.not.ok) error stop 'protected consumer'
        call project%capture(1,file,ok,types=.true.,operands=.false.)
        if (.not.ok) error stop 'protected consumer capture'
        call project%link(.true.,ok)
        if (.not.ok) error stop 'protected link'
        call project%select_file(1,file,ok)
        if (.not.ok) error stop 'protected view'
        call idx%build(file,lookup=project%imports)
        verdict=idx%assignment(3)
        if (verdict%status/=assignment_valid) error stop 'read protected variable'
        verdict=idx%assignment(4)
        call report('decl-protected',verdict%status==assignment_invalid.and.verdict%reason==assignment_destination,.true.)
        call idx%statement_effects(5,r,w)
        if (.not.has(effect_allocate,'b')) error stop 'inline linked allocatable'
        call idx%statement_effects(6,r,w)
        call report('decl-linked-alloc',has(effect_allocate,'a'),.true.)
        call idx%regions(6,regions,access=.true.)
        call operand(1,f,b)
        call report('decl-linked-shape',f%rank==1.and.f%category==whole.and.b%object_owner/=0)
        call report('decl-linked-flag',iand(b%attributes,is_allocatable)/=0,.true.)
        call idx%statement_effects(7,r,w)
        call idx%regions(7,regions,access=.true.)
        call operand(2,f,b)
        if (iand(b%attributes,is_constant)==0) error stop 'inline linked parameter'
        call idx%statement_effects(8,r,w)
        call idx%regions(8,regions,access=.true.)
        call operand(2,f,b)
        call report('decl-linked-constant',iand(b%attributes,is_constant)/=0,.true.)
        call idx%statement_effects(9,r,w)
        call idx%regions(9,regions,access=.true.)
        call operand(2,f,b)
        if (iand(b%attributes,is_target)==0) error stop 'inline linked target'
        call idx%statement_effects(10,r,w)
        call idx%regions(10,regions,access=.true.)
        call operand(2,f,b)
        call report('decl-linked-target',iand(b%attributes,is_target)/=0,.true.)
        verdict=idx%assignment(11)
        call report('decl-linked-write',verdict%status==assignment_invalid.and.verdict%reason==assignment_destination,.true.)
        verdict=idx%assignment(12)
        if (verdict%status/=assignment_invalid) error stop 'separate protected'
        call idx%statement_effects(13,r,w)
        call idx%regions(13,regions,access=.true.)
        call operand(1,f,b)
        if (f%rank/=2) error stop 'linked named vector'
        verdict=idx%assignment(16)
        call report('extent-import-vector',verdict%status==assignment_valid)
        verdict=idx%assignment(17)
        call report('extent-import-scalar',verdict%status==assignment_valid)
        verdict=idx%assignment(18)
        call report('extent-import-array',verdict%status==assignment_invalid.and.verdict%reason==assignment_shape)
        call project%select_file(2,provider,ok)
        if (.not.ok) error stop 'protected provider view'
        call idx%build(provider,lookup=project%imports)
        verdict=idx%assignment(18)
        if (verdict%status/=assignment_valid) error stop 'host protected definition'
    end subroutine

    subroutine inspect(source,s,kind)
        character(*), intent(in) :: source
        integer, intent(in) :: s,kind
        logical :: ok
        call file%load_string('review.f90',source,ok)
        if (.not.ok) error stop 'review source'
        call idx%build(file)
        if (s>idx%count()) error stop 'review statement missing'
        if (idx%items(s)%kind/=kind) error stop 'review statement kind'
        call idx%regions(s,regions,access=.true.)
        call idx%statement_effects(s,r,w)
    end subroutine

    logical function has(op,name,phase,evidence)
        integer, intent(in) :: op
        character(*), intent(in) :: name
        integer, optional, intent(in) :: phase,evidence
        integer :: j
        has=.false.
        do j=1,r%count
            associate(e=>r%events(j))
                if (e%operation/=op.or.e%subject==0) cycle
                if (present(phase)) then
                    if (phase/=e%phase) cycle
                end if
                if (present(evidence)) then
                    if (evidence/=e%evidence) cycle
                end if
                if (idx%spelling(r%subjects(e%subject)%token)/=name) cycle
                has=.true.
                return
            end associate
        end do
    end function

    subroutine report(key,observed,required,gap,contrary)
        character(*), intent(in) :: key
        logical, intent(in) :: observed
        logical, optional, intent(in) :: required,contrary
        integer, optional, intent(in) :: gap
        character(12) :: answer
        answer=merge('observed','missing ',observed)
        if (present(contrary)) then
            if (contrary.and..not.observed) answer='contradicted'
        end if
        print '(a,1x,a)',key,trim(answer)
        if (present(required)) then
            if (required.and..not.observed) error stop 'review control failed'
        end if
        if (present(gap)) then
            if (.not.observed.and.iand(r%gaps,gap)==0) error stop 'review coverage gap changed'
        end if
    end subroutine
end program
