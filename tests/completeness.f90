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
    use symbols, only: procedure_binding
    use declarations, only: attr_volatile
    use flint_roles, only: role_pointer, role_target
    use flint_effects, only: effect_define, effect_read, effect_invoke, effect_finalize, effect_undefine, &
        phase_entry, evidence_implicit, select_index, gap_io, gap_implicit, gap_body, gap_control, gap_alias
    use declared_types, only: whole, boolean, floating, is_pointer, is_target, is_allocatable, is_unlimited, is_procedure
    use flint_source, only: source_file, token
    use flint_lexical, only: lexical_form
    implicit none
    type(analysis_file), target :: file
    type(semantic_index) :: idx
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
contains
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
