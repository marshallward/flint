program test_effects
    use flint_semantics, only: analysis_file, semantic_index, statement_effects, effect_workspace
    use flint_analysis, only: analysis_set
    use flint_flow, only: flow_cursor, procedure_summary, summarize, propagate
    use flint_effects, only: select_index, select_range, select_component, effect_ieee, gap_environment
    use flint_effects, only: loop_iteration, condition_true, condition_false, mask_true, mask_false, selected_arm, &
        gap_control, gap_alias
    use flint_effects, only: effect_read, effect_define, effect_undefine, effect_invoke, effect_shape, &
        effect_associate, effect_disassociate, effect_target, effect_allocate, effect_deallocate, effect_io, &
        effect_sync, effect_invalidate, gap_body, gap_interface, gap_io, gap_statement, phase_entry, phase_iteration
    implicit none
    type(analysis_file), target :: file
    type(semantic_index), target :: idx
    type(statement_effects) :: r
    type(effect_workspace) :: w
    type(flow_cursor) :: cursor
    type(procedure_summary), allocatable :: units(:)
    integer :: j,t
    logical :: ok
    call file%load_string('effects.f90','program probe; integer, target :: x; integer :: i,a(10),b(10); '// &
        'integer, pointer :: p; integer, allocatable :: v(:); character(12) :: buf; namelist /g/ x; '// &
        'a(i)=b(i)+x; if(i>0) a(i)=0; where(a>0) a=b; p=>x; p=2; nullify(p); '// &
        'call put(c=x,a=i); call unknown(x); i=size(a); allocate(v(3)); deallocate(v); '// &
        'write(buf,*) x; read(*,nml=g,iostat=i); sync all; x=f(z=i); call reset(p,v); p=>null(); '// &
        'call touch(p); '// &
        'contains; subroutine put(a,c); integer,value::a; integer,intent(out)::c; end subroutine; '// &
        'integer function f(z); integer,intent(in)::z; f=z; end function; subroutine reset(q,d); '// &
        'integer,pointer,intent(out)::q; integer,allocatable,intent(out)::d(:); end subroutine; '// &
        'subroutine touch(q); integer,pointer,intent(in)::q; end subroutine; end',ok)
    if (.not.ok) error stop 'effects input'
    call idx%build(file)
    call query(8)
    if (.not.r%complete().or.r%count/=5) error stop 'assignment coverage'
    j=find(effect_define,'a')
    associate(o=>r%subjects(r%events(j)%subject))
        if (.not.o%selected.or.o%tokens%last-o%tokens%first/=3) error stop 'element span'
        t=o%root%declaration_token
        if (t==0) error stop 'object identity'
    end associate
    j=find(effect_read,'i')
    if (.not.r%subjects(r%events(j)%subject)%selector) error stop 'selector'
    call query(9)
    j=find(effect_define,'a')
    if (r%events(j)%guard/=9) error stop 'guard'
    j=find(effect_read,'i')
    if (r%events(j)%guard/=0) error stop 'guard condition'
    call query(10)
    j=find(effect_define,'a')
    if (.not.r%events(j)%masked) error stop 'where mask'
    call query(11)
    j=find(effect_associate,'p')
    j=find(effect_target,'x')
    call query(12)
    j=find(effect_define,'p')
    if (.not.r%subjects(r%events(j)%subject)%indirect) error stop 'pointer target'
    call query(13)
    j=find(effect_disassociate,'p')
    call query(14)
    j=find(effect_invoke,'put')
    j=find(effect_undefine,'x')
    if (r%events(j)%dummy/=2.or.r%events(j)%phase/=phase_entry.or.r%events(j)%possible) error stop 'OUT'
    j=find(effect_read,'i')
    if (r%events(j)%dummy/=1.or.iand(r%gaps,gap_body)==0) error stop 'VALUE'
    call query(15)
    if (iand(r%gaps,gap_interface)==0) error stop 'missing interface'
    call query(16)
    j=find(effect_shape,'a')
    call query(17)
    j=find(effect_allocate,'v')
    j=find(effect_undefine,'v')
    call query(18)
    j=find(effect_deallocate,'v')
    j=find(effect_undefine,'v')
    call query(19)
    j=find(effect_define,'buf')
    if (r%events(1)%operation/=effect_io) error stop 'internal file'
    call query(20)
    if (iand(r%gaps,gap_io)==0) error stop 'namelist'
    call query(21)
    if (r%events(1)%operation/=effect_sync) error stop 'sync'
    call query(22)
    j=find(effect_read,'i')
    if (r%events(j)%dummy/=1.or..not.r%events(j)%possible) error stop 'function argument'
    call query(23)
    j=find(effect_invalidate,'p')
    j=find(effect_deallocate,'v')
    call query(24)
    j=find(effect_disassociate,'p')
    if (r%events(j)%possible) error stop 'NULL disassociation'
    call query(25)
    j=find(effect_define,'p')
    if (.not.r%events(j)%possible.or.any(r%events(:r%count)%operation==effect_associate)) &
        error stop 'pointer IN protects association'
    call query(1)
    if (r%count/=0.or.iand(r%gaps,gap_statement)==0) error stop 'reset'
    call query(8)
    j=find(effect_define,'a')
    if (r%subjects(r%events(j)%subject)%root%declaration_token/=t) error stop 'reuse'
    call file%load_string('flow.f90','program demo; integer,target::x; integer,pointer::p; integer y; '// &
        'p=>x; x=1; p=2; y=x; if(x>0) x=3; y=x+y; call first; contains; '// &
        'recursive subroutine first; call second; end subroutine; '// &
        'recursive subroutine second; print *,x; call first; end subroutine; end',ok)
    if (.not.ok) error stop 'flow input'
    call idx%build(file)
    do t=5,8
        call query(t)
        call cursor%advance(idx,r)
    end do
    j=find(effect_read,'x')
    if (cursor%previous(j)/=7) error stop 'pointer definition'
    do t=9,10
        call query(t)
        call cursor%advance(idx,r)
    end do
    j=find(effect_read,'x')
    if (cursor%previous(j)/=0) error stop 'conditional barrier'
    j=find(effect_read,'y')
    if (cursor%previous(j)/=8) error stop 'unchanged at IF join'
    call summarize(idx,units)
    if (size(units)/=3) error stop 'procedure count'
    if (btest(units(1)%direct,effect_io).or..not.all(btest(units%reachable,effect_io))) &
        error stop 'recursive propagation'
    call file%load_string('parts.f90','program parts; type cell; integer v(8); end type; type(cell) a(3); '// &
        'integer i,n; real x; a(i)%v(1:n:2)=0; n=size(array=a); x=x+1.; end',ok)
    if (.not.ok) error stop 'parts input'
    call idx%build(file)
    call query(8)
    j=find(effect_define,'v')
    associate(o=>r%subjects(r%events(j)%subject))
        if (o%last-o%first/=2) error stop 'nested path'
        if (any(r%selections(o%first:o%last)%kind/=[select_index,select_component,select_range])) &
            error stop 'component and section'
        if (idx%spelling(o%root%declaration_token)/='a') error stop 'component root'
    end associate
    call query(9)
    j=find(effect_shape,'a')
    call query(10)
    if (.not.any(r%events(:r%count)%operation==effect_ieee).or.iand(r%gaps,gap_environment)==0) &
        error stop 'floating environment'
    call file%load_string('guards.f90','program g; integer i,x,a(4); do i=1,4; if(i==1) then; x=1; '// &
        'else if(i==2) then; if(x>0) x=2; else; x=3; end if; end do; '// &
        'where(a>0); a=0; elsewhere(a<0); a=1; elsewhere; a=2; end where; '// &
        'select case(i); case(1); x=4; case default; x=5; end select; end',ok)
    if (.not.ok) error stop 'guard input'
    call idx%build(file)
    call query(9)
    if (.not.r%complete().or.r%ncontrols/=3) error stop 'ELSE coverage'
    if (any(r%controls(:3)%kind/=[loop_iteration,condition_false,condition_false])) error stop 'ELSE'
    if (any(r%controls(:3)%statement/=[3,4,6])) error stop 'ELSE predicates'
    call query(7)
    j=find(effect_define,'x')
    if (r%events(j)%depth/=4.or.any(r%controls(:4)%kind/=[loop_iteration,condition_false, &
        condition_true,condition_true])) error stop 'nested action'
    j=find(effect_read,'x')
    if (r%events(j)%depth/=3.or.r%events(j)%guard/=6) error stop 'nested condition'
    call query(6)
    if (r%ncontrols/=2.or.r%controls(2)%kind/=condition_false) error stop 'ELSE IF evaluation'
    call query(15)
    if (.not.r%complete().or.r%ncontrols/=2.or.any(r%controls(:2)%kind/=[mask_false,mask_true])) &
        error stop 'masked elsewhere'
    call query(17)
    if (any(r%controls(:2)%kind/=mask_false)) error stop 'remaining mask'
    call query(23)
    if (r%ncontrols/=1.or.r%controls(1)%kind/=selected_arm.or.r%controls(1)%statement/=22) error stop 'default case'
    call query(5)
    if (r%ncontrols/=2.or.r%controls(2)%kind/=condition_true) error stop 'control reuse'
    call query(3)
    if (.not.r%complete().or.count(r%events(:r%count)%phase==phase_iteration)/=2) error stop 'DO increment'
    call file%load_string('open.f90','program bad; integer x; if (x>1) then; x=0; end',ok)
    call idx%build(file)
    call query(4)
    if (iand(r%gaps,gap_control)==0) error stop 'unterminated IF'
    call file%load_string('concurrent.f90','program c; integer a(3),i; do concurrent(i=1:3); a(i)=i; end do; end',ok)
    if (.not.ok) error stop 'concurrent input'
    call idx%build(file)
    do t=3,5
        call query(t)
        if (iand(r%gaps,gap_control)==0) error stop 'concurrent locality or termination gap'
    end do
    call file%load_string('alias.f90','program aliases; integer x,y,a(2); associate(u=>x); associate(v=>u); '// &
        'v=3; y=x; end associate; end associate; associate(u=>a(1)); u=0; end associate; end',ok)
    if (.not.ok) error stop 'association input'
    call idx%build(file)
    call query(5)
    j=find(effect_define,'v')
    if (.not.r%complete().or.r%ncontrols/=0) error stop 'bare association'
    associate(o=>r%subjects(r%events(j)%subject))
        if (o%alias==0.or.o%root%declaration_token==0) error stop 'associate identity'
        if (idx%spelling(o%root%declaration_token)/='x') error stop 'nested associate'
    end associate
    call cursor%reset()
    call cursor%advance(idx,r)
    call query(6)
    call cursor%advance(idx,r)
    j=find(effect_read,'x')
    if (cursor%previous(j)/=5) error stop 'associate write'
    call query(10)
    if (iand(r%gaps,gap_alias)==0) error stop 'section alias gap'
    call file%load_string('forward.f90','module m; contains; subroutine relay(a,b,c); integer a(3),b,c; '// &
        'call sink(z=c,y=a(2),x=b); end subroutine; subroutine sink(x,y,z); integer,intent(in)::x; '// &
        'integer,intent(inout)::y; integer,value::z; y=x; z=0; end subroutine; end module',ok)
    if (.not.ok) error stop 'forwarding input'
    call idx%build(file)
    call summarize(idx,units)
    if (size(units)/=2) error stop 'forwarding units'
    associate(a=>units(1)%arguments)
        if (size(a)/=3) error stop 'forwarding dummies'
        if (btest(a(1)%direct,effect_define).or..not.btest(a(1)%reachable,effect_define)) &
            error stop 'forwarded definition'
        if (.not.btest(a(1)%selected,effect_define)) error stop 'forwarded element'
        if (.not.btest(a(2)%reachable,effect_read).or.btest(a(2)%reachable,effect_define)) error stop 'input forwarding'
        if (btest(a(3)%reachable,effect_define)) error stop 'VALUE write escaped'
    end associate
    call file%load_string('recursive.f90','module cycle; contains; recursive subroutine first(x); integer x; '// &
        'call second(x); end subroutine; recursive subroutine second(y); integer y; '// &
        'if(y>0) call first(y); y=1; end subroutine; end module',ok)
    if (.not.ok) error stop 'recursive forwarding input'
    call idx%build(file)
    call summarize(idx,units)
    if (btest(units(1)%arguments(1)%direct,effect_define)) error stop 'permission became a definition'
    if (.not.btest(units(1)%arguments(1)%reachable,effect_define)) error stop 'recursive dummy propagation'
    block
        type(analysis_set), target :: project
        type(analysis_file), target :: provider
        type(procedure_summary), allocatable :: other(:),both(:)
        call project%reserve(2)
        call provider%load_string('api.f90','module api; contains; subroutine show(x); '// &
            'integer,intent(in)::x; print *,x; end subroutine; end module',ok)
        if (.not.ok) error stop 'provider'
        call project%capture(2,provider,ok,types=.true.,operands=.false.)
        if (.not.ok) error stop 'capture api'
        call file%load_string('app.f90','subroutine app(i); use api,only: put=>show; integer i; call put(i); end',ok)
        if (.not.ok) error stop 'app'
        call project%capture(1,file,ok,types=.true.,operands=.false.)
        if (.not.ok) error stop 'capture app'
        call project%link(.true.,ok)
        if (.not.ok) error stop 'link'
        call project%select_file(1,file,ok)
        if (.not.ok) error stop 'select app'
        call idx%build(file,lookup=project%imports)
        call summarize(idx,units)
        call project%select_file(2,provider,ok)
        if (.not.ok) error stop 'select api'
        call idx%build(provider,lookup=project%imports)
        call summarize(idx,other)
        both=[units,other]
        call propagate(both)
        if (.not.btest(both(1)%reachable,effect_io)) error stop 'linked propagation'
        if (.not.btest(both(1)%arguments(1)%reachable,effect_read)) error stop 'linked dummy propagation'
    end block
contains
    subroutine query(s)
        integer, intent(in) :: s
        call idx%statement_effects(s,r,w)
    end subroutine

    integer function find(op,name) result(k)
        integer, intent(in) :: op
        character(*), intent(in) :: name
        do k=1,r%count
            if (r%events(k)%operation/=op.or.r%events(k)%subject==0) cycle
            if (idx%spelling(r%subjects(r%events(k)%subject)%token)==name) return
        end do
        print *,r%statement,op,name,r%gaps
        error stop 'missing effect'
    end function
end program
