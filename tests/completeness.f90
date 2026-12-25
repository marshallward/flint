! Narrow witnesses for J3/24-007. Require positive controls and report
! open questions separately so improving an answer is never a regression.
program test_completeness
    use flint_semantics, only: semantic_index, analysis_file, region_list, expression_tree, reference_binding, &
        type_fact, reference_node, data_binding, statement_effects, effect_workspace, arguments_valid, is_assumed_size
    use flint_semantics, only: statement_form, expression_requirement
    use flint_statements, only: stmt_assignment, stmt_read, stmt_call, stmt_end_construct, stmt_deallocate, stmt_if_stmt
    use flint_effects, only: effect_define, effect_read, effect_invoke, effect_finalize, effect_undefine, &
        phase_entry, evidence_implicit, select_index, gap_io, gap_implicit, gap_body, gap_control, gap_alias
    use declared_types, only: whole
    use flint_source, only: source_file, token
    use flint_lexical, only: lexical_form
    implicit none
    type(analysis_file), target :: file
    type(semantic_index) :: idx
    type(region_list) :: regions
    type(expression_tree) :: tree
    type(reference_binding), allocatable :: refs(:)
    type(reference_binding) :: call_ref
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
    call report('namelist',has(effect_define,'x'),gap=gap_io)

    call inspect('module m; type t; integer n; end type; interface assignment(=); module procedure put; '// &
        'end interface; contains; subroutine run(x); type(t) x; x=1; end subroutine; '// &
        'subroutine put(x,n); type(t),intent(out)::x; integer,intent(in)::n; x%n=n; end subroutine; end module', &
        11,stmt_assignment)
    call report('defined-assignment',has(effect_invoke,'put',evidence=evidence_implicit),gap=gap_implicit)

    call inspect('program p; logical y; integer z; y=.true..or.f(z); contains; logical function f(a); '// &
        'integer,intent(inout)::a; a=1; f=.true.; end function; end',4,stmt_assignment)
    if (.not.has(effect_invoke,'f')) error stop 'missing function call'
    call report('optional-evaluation',has(effect_undefine,'z',evidence=evidence_implicit),gap=gap_body)

    call inspect('module m; type t; integer n; contains; final :: finish; end type; contains; '// &
        'subroutine run; block; type(t) x; x%n=1; end block; end subroutine; '// &
        'subroutine finish(a); type(t) a; end subroutine; end module',12,stmt_end_construct)
    call report('block-final',has(effect_finalize,'x').and.has(effect_invoke,'finish'),gap=gap_control)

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
contains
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

    subroutine report(key,observed,required,gap)
        character(*), intent(in) :: key
        logical, intent(in) :: observed
        logical, optional, intent(in) :: required
        integer, optional, intent(in) :: gap
        print '(a,1x,a)',key,trim(merge('observed','missing ',observed))
        if (present(required)) then
            if (required.and..not.observed) error stop 'review control failed'
        end if
        if (present(gap)) then
            if (.not.observed.and.iand(r%gaps,gap)==0) error stop 'review coverage gap changed'
        end if
    end subroutine
end program
