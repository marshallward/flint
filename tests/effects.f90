program test_effects
    use flint_semantics, only: analysis_file, semantic_index, statement_effects, effect_workspace
    use flint_analysis, only: analysis_set
    use flint_flow, only: flow_cursor, procedure_summary, summarize, propagate
    use flint_effects, only: select_index, select_range, select_component, effect_ieee, gap_environment
    use flint_effects, only: effect_read, effect_define, effect_undefine, effect_invoke, effect_shape, &
        effect_associate, effect_disassociate, effect_target, effect_allocate, effect_deallocate, effect_io, &
        effect_sync, effect_invalidate, gap_body, gap_interface, gap_io, gap_statement, phase_entry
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
    call query(18)
    j=find(effect_deallocate,'v')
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
        call file%load_string('app.f90','program app; use api,only: put=>show; integer i; call put(i); end',ok)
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
