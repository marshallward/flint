program test_effects
    use flint_semantics, only: analysis_file, semantic_index, statement_effects, effect_workspace
    use flint_analysis, only: analysis_set
    use flint_flow, only: flow_cursor, transfer_cursor, procedure_summary, summarize, propagate
    use flint_flow, only: overlap, iteration_overlap, overlap_shared, overlap_disjoint, overlap_unknown
    use flint_flow, only: iteration_distance, distance_info, distance_candidate, distance_disjoint, distance_unknown
    use flint_effects, only: select_index, select_range, select_component, effect_ieee, gap_environment
    use flint_effects, only: locality_init, locality_local, locality_reduce, locality_shared, locality_index, &
        phase_termination, phase_iteration_end, effect_type, effect_length, effect_finalize, effect_pending, &
        effect_wait, phase_eof, phase_eor, phase_error, phase_completion, phase_success, gap_intrinsic, evidence_implicit
    use flint_effects, only: effect_random, effect_clock, effect_transfer, evidence_intrinsic
    use intrinsic_actions, only: action_contract, intrinsic_contract
    use intrinsic_catalog, only: procedures, generic_subroutine
    use flint_effects, only: loop_iteration, condition_true, condition_false, mask_true, mask_false, selected_arm, &
        gap_control, gap_alias, gap_implicit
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
    if (.not.r%subjects(r%events(j)%subject)%intrinsic_allocatable) error stop 'allocation type'
    if (.not.r%allocation_gap_only.or.r%gaps/=gap_implicit) error stop 'allocation gap'
    j=find(effect_undefine,'v')
    call query(18)
    j=find(effect_deallocate,'v')
    if (.not.r%subjects(r%events(j)%subject)%intrinsic_allocatable) error stop 'deallocation type'
    j=find(effect_undefine,'v')
    call query(19)
    if (r%allocation_gap_only) error stop 'stale allocation gap'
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
    if (.not.r%ieee_action.or.r%storage_gaps(.false.)/=0.or.r%complete()) error stop 'IEEE versus storage'
    r%other_environment=.true.
    if (r%storage_gaps(.false.)/=gap_environment) error stop 'mixed environment'
    call file%load_string('split.f90','subroutine check(x); integer x; if(x<0) return; '// &
        'if (test(x)) call update(x); x=1; end',ok)
    if (.not.ok) error stop 'single-line IF input'
    call idx%build(file)
    call query(3)
    if (r%condition_gaps/=0.or.iand(r%gaps,gap_statement)==0) error stop 'return gap belongs to action'
    call query(4)
    if (r%condition_gaps<=0) error stop 'unresolved condition'
    call query(5)
    if (r%condition_gaps/=-1) error stop 'stale condition gaps'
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
    ! A WHERE test belongs to the selected arm. Its assignment adds a
    ! mask, while the reduction retains only the arm and loop predicates.
    call file%load_string('arm_masks.f90','program p; integer i,a(3),b(3); logical m(3); '// &
        'do i=1,3; select case(i); case(2); where(m) a=sum(b); end select; end do; end',ok)
    if (.not.ok) error stop 'arm mask input'
    call idx%build(file)
    call query(7)
    if (r%ncontrols/=3) error stop 'arm mask depth'
    if (any(r%controls(:3)%kind/=[loop_iteration,selected_arm,mask_true])) error stop 'arm mask predicates'
    call check_mask(effect_read,'m',2,6,.false.)
    call check_mask(effect_define,'a',3,7,.true.)
    call check_mask(effect_read,'b',2,6,.false.)
    call query(8)
    if (r%count/=0.or.r%ncontrols/=1.or..not.r%complete()) error stop 'end select retains loop only'
    call query(9)
    if (r%count/=0.or.r%ncontrols/=0.or..not.r%complete()) error stop 'end do repeats header'
    call query(6)
    if (r%count/=0.or.r%ncontrols/=1.or..not.r%complete()) error stop 'case constant evaluation'
    call file%load_string('masked.f90','program p; integer a(2),b(2),c(2),i; logical m(2); '// &
        'do i=1,2; if(i>0) then; where(m); where(b>sum(c)); a=abs(b)+sum(c); end where; '// &
        'elsewhere; a=[c(2),c(1)]+b; end where; end if; end do; '// &
        'where(m) a=total(b)+each(c); where(m) a=external_fn(c); contains; '// &
        'integer function total(x); integer x(2); total=sum(x); end function; '// &
        'elemental integer function each(x); integer,intent(in)::x; each=x; end function; end',ok)
    if (.not.ok) error stop 'masked input'
    call idx%build(file)
    call query(8)
    call check_mask(effect_read,'c',2,5,.false.)
    call check_mask(effect_invoke,'sum',2,5,.false.)
    call check_mask(effect_read,'b',4,7,.true.)
    call check_mask(effect_define,'a',4,7,.true.)
    call query(7)
    call check_mask(effect_read,'c',2,5,.false.)
    call check_mask(effect_read,'b',3,6,.true.)
    call query(11)
    call check_mask(effect_read,'c',2,5,.false.)
    call check_mask(effect_read,'b',3,10,.true.)
    call query(15)
    call check_mask(effect_invoke,'total',0,0,.false.)
    call check_mask(effect_invoke,'each',1,15,.true.)
    call query(16)
    if (iand(r%gaps,gap_control)==0) error stop 'unknown elementality'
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
        call idx%statement_effects(t,r,w,concurrent_controls=.true.)
        if (iand(r%gaps,gap_control)/=0) error stop 'supported concurrent control'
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
    j=find(effect_define,'u')
    if (iand(r%gaps,gap_alias)/=0.or.r%nselections/=1) error stop 'element alias'
    if (r%selections(1)%bounds%lower/=1) error stop 'element bound'
    call file%load_string('overlap.f90','program o; integer,target::a(12); integer,pointer::p(:); integer i,x; '// &
        'a(1:9:2)=a(10:2:-2); a(2:10:2)=a(10:2:-2); a(3:1)=a(1:0); a(i)=a(2); '// &
        'p=>a(10:2:-2); p=0; x=a(4); x=a(3); associate(b=>a(1:5)); b=a(5:9); end associate; end',ok)
    if (.not.ok) error stop 'overlap input'
    call idx%build(file)
    call query(5)
    if (overlap(idx,r,1,2)/=overlap_disjoint) error stop 'even and odd'
    call query(6)
    if (overlap(idx,r,1,2)/=overlap_shared) error stop 'reversed progression'
    call query(7)
    if (overlap(idx,r,1,2)/=overlap_disjoint) error stop 'empty section'
    call query(8)
    if (overlap(idx,r,1,r%nsubjects)/=overlap_unknown) error stop 'symbolic subscript'
    call cursor%reset()
    do t=9,11
        call query(t)
        call cursor%advance(idx,r)
    end do
    j=find(effect_read,'a')
    if (cursor%previous(j)/=10) error stop 'pointer section definition'
    call query(12)
    call cursor%advance(idx,r)
    j=find(effect_read,'a')
    if (cursor%previous(j)/=0) error stop 'outside pointer section'
    call query(14)
    if (overlap(idx,r,1,2)/=overlap_shared) error stop 'associate section'
    call file%load_string('offset.f90','program offsets; integer,parameter::n=3,m=3; integer a(20); '// &
        'a(n:n+6:2)=a(n+7:n+1:-2); a(n+1)=a(n+1); a(n)=a(m); a(n)=a(3); end',ok)
    if (.not.ok) error stop 'symbolic input'
    call idx%build(file)
    do t=4,7
        call query(t)
        j=find(effect_read,'a')
        select case(t)
        case(4)
            if (overlap(idx,r,1,r%events(j)%subject)/=overlap_disjoint) error stop 'symbolic parity'
        case(5)
            if (overlap(idx,r,1,r%events(j)%subject)/=overlap_shared) error stop 'same offset'
        case default
            if (overlap(idx,r,1,r%events(j)%subject)/=overlap_unknown) error stop 'unrelated origins'
        end select
    end do
    call file%load_string('indices.f90','program indices; integer i,j,k,a(20,20); do j=2,18; do i=2,18; '// &
        'a(i,j)=a(I,j); a(i+1,j)=a(1+i,j); a(i,j)=a(i-1,j); a(i,j)=a(j,i); '// &
        'a(k,j)=a(k,j+1); a(i,j)=a(i+2*k,j); a(i,j)=a(2,j); '// &
        'block; integer i; a(i,j)=a(i,j); end block; end do; end do; '// &
        'do concurrent(i=2:18,j=2:18); a(i,j)=a(i,j); a(i,j)=a(i,j-1); a(i,j)=a(j,i); end do; '// &
        'a(i,j)=a(i,j); end',ok)
    if (.not.ok) error stop 'loop indices input'
    call idx%build(file)
    call check_indices(5,overlap_shared)
    if (any(r%selections(:4)%loop_opening/=[4,3,4,3])) error stop 'nested loop bindings'
    if (any(r%selections(:4)%bounds%stride/=0).or.any(r%selections(:4)%origin/=0)) error stop 'mutable bound'
    if (r%selections(1)%index_token/=r%controls(2)%index_token) error stop 'counted index'
    call check_indices(6,overlap_shared)
    if (any(r%selections(:4)%offset/=[1,0,1,0])) error stop 'commuted offset'
    call check_indices(7,overlap_disjoint)
    if (r%selections(3)%offset/=-1) error stop 'negative offset'
    call check_indices(8,overlap_unknown)
    call check_indices(9,overlap_disjoint)
    call check_indices(10,overlap_unknown)
    call check_indices(11,overlap_unknown)
    call check_indices(14,overlap_unknown)
    if (r%selections(1)%index_token/=0) error stop 'shadowed index'
    call check_indices(19,overlap_shared)
    if (any(r%selections(:4)%loop_opening/=18)) error stop 'concurrent opening'
    if (r%selections(1)%index_token==r%selections(2)%index_token) error stop 'distinct concurrent indices'
    j=find(effect_read,'i')
    if (r%selections(1)%index_token/=r%subjects(r%events(j)%subject)%local_token) error stop 'concurrent index'
    call check_indices(20,overlap_disjoint)
    call check_indices(21,overlap_unknown)
    call check_indices(23,overlap_unknown)
    if (any(r%selections(:4)%index_token/=0)) error stop 'stale index'
    call file%load_string('mask.f90','program mask; integer i,j,a(20,20); '// &
        'do concurrent(i=1:a(i,1),j=1:10,a(i,j)>a(i+1,j)); a(i,j)=1; end do; end',ok)
    if (.not.ok) error stop 'concurrent mask input'
    call idx%build(file)
    call query(3)
    if (r%nselections/=6) error stop 'mask selections'
    if (any(r%selections(:2)%loop_opening/=0)) error stop 'concurrent limits use outer names'
    if (any(r%selections(3:6)%loop_opening/=3)) error stop 'mask indices'
    if (r%selections(5)%offset/=1) error stop 'mask offset'
    t=r%selections(3)%index_token
    block
        type(statement_effects) :: header
        integer :: k,body,reads(3),n
        header=r
        call query(4)
        if (t==0.or.r%selections(1)%index_token/=t) error stop 'mask and body index identity'
        body=r%events(find(effect_define,'a'))%subject
        n=0
        do k=1,header%nsubjects
            if (.not.header%subjects(k)%selected) cycle
            n=n+1
            if (n>3) error stop 'extra mask access'
            reads(n)=k
        end do
        if (n/=3) error stop 'missing mask access'
        if (iteration_overlap(idx,header,reads(1),r,body,3)/=overlap_unknown) error stop 'bound outside iteration'
        if (iteration_overlap(idx,header,reads(2),r,body,3)/=overlap_shared) error stop 'mask and body'
        if (iteration_overlap(idx,header,reads(3),r,body,3)/=overlap_disjoint) error stop 'shifted mask and body'
    end block
    call check_iteration_overlap()
    call check_distances()
    call file%load_string('join.f90','program join; integer x,y,z; logical flag; x=1; y=2; if(flag)then; '// &
        'y=x; z=y; else; z=y; end if; z=x+y; end',ok)
    if (.not.ok) error stop 'join input'
    call idx%build(file)
    call cursor%reset()
    do t=4,12
        call query(t)
        call cursor%advance(idx,r)
        select case(t)
        case(8)
            j=find(effect_read,'y')
            if (cursor%previous(j)/=7) error stop 'within IF arm'
        case(10)
            j=find(effect_read,'y')
            if (cursor%previous(j)==7) error stop 'definition crossed ELSE'
        case(12)
            j=find(effect_read,'x')
            if (cursor%previous(j)/=4) error stop 'unchanged IF input'
            j=find(effect_read,'y')
            if (cursor%previous(j)/=0) error stop 'ambiguous IF output'
        end select
    end do
    call file%load_string('iteration.f90','program locality; integer i,x,v,total,a(4); '// &
        'do concurrent(i=1:4,i>1) local(x) local_init(v) shared(a) reduce(+:total); '// &
        'x=v+a(i); total=total+x; end do; end',ok)
    if (.not.ok) error stop 'locality input'
    call idx%build(file)
    call query(3)
    j=find(effect_define,'i')
    if (r%subjects(r%events(j)%subject)%locality/=locality_index) error stop 'concurrent index'
    j=find(effect_read,'i')
    if (r%subjects(r%events(j)%subject)%locality/=locality_index) error stop 'mask index'
    j=find(effect_undefine,'v')
    if (r%events(j)%phase/=phase_iteration_end) error stop 'LOCAL_INIT end'
    j=find(effect_define,'total')
    if (r%events(j)%phase/=phase_termination) error stop 'reduction outside'
    call query(4)
    j=find(effect_define,'x')
    if (r%subjects(r%events(j)%subject)%locality/=locality_local) error stop 'local definition'
    j=find(effect_read,'v')
    if (r%subjects(r%events(j)%subject)%locality/=locality_init) error stop 'local init read'
    j=find(effect_read,'a')
    if (r%subjects(r%events(j)%subject)%locality/=locality_shared) error stop 'shared object'
    call query(5)
    j=find(effect_define,'total')
    if (r%subjects(r%events(j)%subject)%locality/=locality_reduce) error stop 'iteration reduction'
    do t=3,6
        call idx%statement_effects(t,r,w,concurrent_controls=.true.)
        if (iand(r%gaps,gap_control)==0) error stop 'unresolved concurrent locality'
    end do
    call file%load_string('cleanup.f90','module resources; type resource; integer x; contains; '// &
        'final :: cleanup; end type; contains; subroutine assign(a,b); type(resource) a,b; a=b; end subroutine; '// &
        'subroutine cleanup(x); type(resource) x; print *,x%x; end subroutine; end module',ok)
    if (.not.ok) error stop 'final input'
    call idx%build(file)
    call query(10)
    j=find(effect_finalize,'a')
    j=find(effect_invoke,'cleanup')
    if (.not.r%events(j)%possible.or.r%events(j)%evidence/=evidence_implicit) error stop 'implicit invocation'
    call summarize(idx,units)
    if (.not.btest(units(1)%reachable,effect_io)) error stop 'finalization call edge'
    call file%load_string('exit.f90','module m; type t; integer :: n=2; contains; final :: finish; end type; '// &
        'contains; subroutine run; type(t) x; end subroutine; subroutine finish(a); type(t) a; print *,a%n; '// &
        'end subroutine; end module',ok)
    if (.not.ok) error stop 'exit summary input'
    call idx%build(file)
    call summarize(idx,units)
    if (.not.btest(units(1)%direct,effect_define)) error stop 'entry component missing from summary'
    if (.not.btest(units(1)%direct,effect_finalize)) error stop 'END cleanup missing from summary'
    if (.not.btest(units(1)%reachable,effect_io)) error stop 'END finalization call edge'
    call file%load_string('initial.f90','subroutine s; integer :: x=1; integer y; data y/3/; end',ok)
    if (.not.ok) error stop 'initial state input'
    call idx%build(file)
    call summarize(idx,units)
    if (btest(units(1)%direct,effect_define)) error stop 'initial state became an executable write'
    call file%load_string('dynamic.f90','module dyn; type base; integer y; contains; final :: finish; end type; '// &
        'type,extends(base)::resource; integer x; contains; final :: cleanup; '// &
        'end type; contains; subroutine release(a); class(*),allocatable::a; select type(a); '// &
        'type is(resource); deallocate(a); end select; end subroutine; subroutine cleanup(x); '// &
        'type(resource) x; print *,x%x; end subroutine; subroutine finish(x); type(base) x; end subroutine; end module',ok)
    if (.not.ok) error stop 'guarded finalization'
    call idx%build(file)
    call query(17)
    j=find(effect_invoke,'finish')
    j=find(effect_invoke,'cleanup')
    if (r%events(j)%depth==0) error stop 'unguarded finalization'
    call file%load_string('groups.f90','program overlay; integer a,b,c,d,x(3); equivalence(a,b),(b,c),(x(2),d); '// &
        'a=c; d=x(1); end',ok)
    if (.not.ok) error stop 'storage groups'
    call idx%build(file)
    call query(4)
    j=find(effect_read,'c')
    if (overlap(idx,r,1,r%events(j)%subject)/=overlap_shared.or.iand(r%gaps,gap_alias)==0) error stop 'transitive equivalence'
    call query(5)
    j=find(effect_read,'x')
    if (overlap(idx,r,1,r%events(j)%subject)/=overlap_disjoint) error stop 'equivalence offset ignored'
    j=find(effect_define,'x')
    if (overlap(idx,r,1,r%events(j)%subject)/=overlap_shared) error stop 'associated element definition'
    block
        type(transfer_cursor) :: io
        call file%load_string('pending.f90','program pending; integer,asynchronous::a,b; integer i,j; '// &
            "read(10,asynchronous='yes',id=i) a; read(10,asynchronous='yes',id=j) b; "// &
            "wait(11); wait(10,id=j); wait(10); read(10,asynchronous='yes',id=i) a; i=5; wait(10,id=i); end",ok)
        if (.not.ok) error stop 'pending input'
        call idx%build(file)
        do t=4,11
            call query(t)
            call io%advance(idx,r)
            select case(t)
            case(7,8)
                if (io%count/=1) error stop 'pending transfer count'
                if (io%candidates(1)/=12-t) error stop 'pending transfer origin'
            case default
                if (io%count/=0) error stop 'incorrect pending transfer'
            end select
        end do
    end block
    call file%load_string('io.f90','program io; integer,asynchronous::a(4); integer ios,id,n; character(64) msg; '// &
        "read(10,asynchronous='yes',id=id,iostat=ios,iomsg=msg) a; wait(10,id=id); "// &
        'inquire(unit=10,number=n,iostat=ios); n=kind(a); n=len(msg); n=sum(a); n=abs(ios); '// &
        "read(10,asynchronous='NO') a; read(10,'(i4)',advance='no',size=n) a(1); end",ok)
    if (.not.ok) error stop 'io input'
    call idx%build(file)
    call query(5)
    if (.not.any(r%events(:r%count)%operation==effect_pending)) error stop 'pending input'
    if (.not.any(r%events(:r%count)%phase==phase_eof).or..not.any(r%events(:r%count)%phase==phase_eor)) &
        error stop 'IO message EOF and EOR'
    j=find(effect_define,'a')
    if (r%events(j)%phase/=phase_completion) error stop 'async completion'
    call query(6)
    if (.not.any(r%events(:r%count)%operation==effect_wait)) error stop 'WAIT'
    j=find(effect_read,'id')
    call query(7)
    j=find(effect_undefine,'n')
    if (.not.any(r%events(:r%count)%phase==phase_error)) error stop 'inquire failure'
    call query(8)
    j=find(effect_type,'a')
    call query(9)
    j=find(effect_length,'msg')
    call query(10)
    j=find(effect_read,'a')
    if (.not.r%events(j)%possible) error stop 'reduction possible elements'
    call query(11)
    j=find(effect_read,'ios')
    if (iand(r%gaps,gap_intrinsic)/=0) error stop 'integer ABS'
    call query(12)
    if (any(r%events(:r%count)%operation==effect_pending)) error stop 'synchronous transfer pending'
    call query(13)
    j=find(effect_define,'n')
    if (r%events(j)%phase/=phase_success.or.r%events(j)%possible) error stop 'SIZE success'
    if (.not.any(r%events(:r%count)%subject==r%events(j)%subject.and.r%events(:r%count)%phase==phase_eor.and. &
        r%events(:r%count)%operation==effect_define)) error stop 'SIZE end of record'
    j=find(effect_define,'a')
    if (.not.r%events(j)%possible.or.r%events(j)%phase/=phase_success) error stop 'input success'
    call check_guarded_input()
    block
        type(action_contract) :: c
        do t=1,size(procedures)
            if (procedures(t)%family/=generic_subroutine) cycle
            c=intrinsic_contract(t)
            if (.not.c%known.or.any((c%mode/=0).neqv.(c%form%dummy/=''))) error stop 'subroutine catalog'
        end do
    end block
    call file%load_string('builtins.f90','program b; real x; integer i; integer,allocatable::a(:),b1(:); '// &
        'call random_number(x); call system_clock(count_rate=i); call move_alloc(to=b1,from=a); '// &
        'call mvbits(1,0,1,i,0); call random_number(bad=x); end',ok)
    if (.not.ok) error stop 'intrinsic calls'
    call idx%build(file)
    call query(5)
    if (.not.any(r%events(:r%count)%operation==effect_random)) error stop 'random state'
    j=find(effect_define,'x')
    if (r%events(j)%evidence/=evidence_intrinsic) error stop 'random output'
    call query(6)
    if (.not.any(r%events(:r%count)%operation==effect_clock)) error stop 'clock state'
    j=find(effect_define,'i')
    if (r%events(j)%dummy/=2) error stop 'clock keyword'
    call query(7)
    j=find(effect_transfer,'b1')
    if (r%events(j)%dummy/=2) error stop 'MOVE_ALLOC target'
    j=find(effect_undefine,'a')
    call query(8)
    j=find(effect_define,'i')
    if (.not.r%subjects(r%events(j)%subject)%selected) error stop 'MVBITS partial output'
    call query(9)
    if (iand(r%gaps,gap_interface)==0.or.any(r%events(:r%count)%operation==effect_define)) &
        error stop 'bad keyword projected'
    call file%load_string('shadow.f90','program b; real x; call random_number(x); contains; '// &
        'subroutine random_number(y); real,intent(in)::y; end subroutine; end',ok)
    call idx%build(file)
    call query(3)
    if (any(r%events(:r%count)%operation==effect_random)) error stop 'intrinsic shadows procedure'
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
    call file%load_string('state.f90','module state; integer a(4),b,c,d,e,f; integer,parameter::n=1; contains; '// &
        'subroutine top; call step; end subroutine; subroutine step; integer b; b=n; c=d+e+f; '// &
        'call put(a(2)); end subroutine; subroutine put(x); integer x; x=3; end subroutine; end module',ok)
    if (.not.ok) error stop 'module state'
    call idx%build(file)
    call summarize(idx,units)
    if (units(1)%nstorage/=5.or.units(2)%nstorage/=5.or.units(3)%nstorage/=0) error stop 'module identities'
    do t=1,units(1)%nstorage
        associate(g=>units(1)%storage(t))
            if (g%direct/=0.or.g%owner/=0) error stop 'module direct'
            select case(idx%spelling(g%slot))
            case('a')
                if (.not.btest(g%selected,effect_define)) error stop 'selected module dummy'
            case('c')
                if (.not.btest(g%reachable,effect_define)) error stop 'module assignment'
            case('d','e','f')
                if (.not.btest(g%reachable,effect_read)) error stop 'module read'
            case default
                error stop 'local shadow or constant escaped'
            end select
        end associate
    end do
    block
        type(analysis_set), target :: project
        type(analysis_file), target :: provider
        type(procedure_summary), allocatable :: other(:),both(:)
        call project%reserve(2)
        call provider%load_string('api.f90','module api; integer saved; contains; subroutine show(x); '// &
            'integer,intent(in)::x; saved=x; print *,x; end subroutine; end module',ok)
        if (.not.ok) error stop 'provider'
        call project%capture(2,provider,ok,types=.true.,operands=.false.)
        if (.not.ok) error stop 'capture api'
        call file%load_string('app.f90','subroutine app(i); use api,only: put=>show,old=>saved; '// &
            'integer i; i=old; call put(i); end',ok)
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
        if (both(1)%nstorage/=1.or.both(2)%nstorage/=1) error stop 'linked rename identity'
        associate(g=>both(1)%storage(1))
            if (g%owner==0.or..not.btest(g%direct,effect_read)) error stop 'linked module read'
            if (btest(g%direct,effect_define).or..not.btest(g%reachable,effect_define)) error stop 'linked module write'
        end associate
    end block
    call check_compact_effects()
    call check_dependency_inputs()
contains
    subroutine check_guarded_input()
        use flint_effects, only: evidence_direct, phase_evaluate
        integer :: item,k
        call file%load_string('guard.f90','program guard; integer, asynchronous :: x; integer ios; '// &
            'character(3) mode; logical enabled; if (enabled) read(10,asynchronous=mode,iostat=ios) x; end',ok)
        if (.not.ok) error stop 'guarded input'
        call idx%build(file)
        call query(6)
        item=r%events(find(effect_define,'x'))%subject
        associate(events=>r%events(:r%count))
            if (count(events%subject==item)/=5) error stop 'runtime transfer phases'
            do k=1,size(events)
                if (events(k)%subject/=item) cycle
                if (events(k)%guard/=6.or.events(k)%evidence/=evidence_direct.or.events(k)%dummy/=0) &
                    error stop 'transfer context'
                if (events(k)%possible.neqv.(events(k)%phase/=phase_error.and.events(k)%phase/=phase_eof)) &
                    error stop 'transfer certainty'
            end do
            k=find(effect_define,'ios')
            if (events(k)%phase/=phase_evaluate.or.events(k)%possible) error stop 'status context'
        end associate
    end subroutine

    subroutine check_compact_effects()
        type(statement_effects) :: saved
        integer :: token
        call file%load_string('compact.f90','subroutine run; real a(20); integer i; do i=1,10; '// &
            'a(i)=a(1)+a(2)+a(3)+a(4)+a(5)+a(6)+a(7)+a(8)+a(9); a(i)=a(i)*2.; end do; end',ok)
        if (.not.ok) error stop 'compact effects input'
        call idx%build(file)
        call query(5)
        call query(6)
        if (size(r%subjects)<=r%nsubjects) error stop 'missing spare capacity'
        call r%copy_active(saved)
        if (size(saved%events)/=r%count.or.size(saved%subjects)/=r%nsubjects.or. &
            size(saved%controls)/=r%ncontrols.or.size(saved%selections)/=r%nselections) error stop 'retained capacity'
        if (.not.saved%snapshot%matches(r%snapshot).or.saved%statement/=6.or. &
            .not.saved%ieee_action.or.saved%gaps/=r%gaps) error stop 'retained metadata'
        token=r%subjects(1)%token
        call query(5)
        if (saved%subjects(1)%token/=token.or.saved%nselections/=2) error stop 'retained workspace alias'
        call query(7)
        call r%copy_active(saved)
        if (allocated(saved%events).or.allocated(saved%subjects).or.allocated(saved%selections)) &
            error stop 'empty statement copy'
    end subroutine

    subroutine check_dependency_inputs()
        use control_flow, only: flow_graph, build_flow
        use reaching_definitions, only: reaching_info, analyze_reaching
        use data_dependencies, only: data_graph, build_data_graph
        use loop_dependencies, only: loop_summary, analyze_loop_dependencies, analyze_dependencies
        type(flow_graph) :: g,other
        type(reaching_info) :: info,raw
        type(data_graph) :: deps,partial
        type(loop_summary), allocatable :: loops(:),combined(:)
        integer :: e
        call file%load_string('inputs.f90','subroutine run; integer i,a(8); do i=2,8; a(i)=a(i-1); end do; end; '// &
            'subroutine next; integer x; x=1; end',ok)
        if (.not.ok) error stop 'dependency inputs'
        call idx%build(file)
        call build_flow(idx%context,idx%items,2,5,6,g)
        call build_flow(idx%context,idx%items,8,9,10,other)
        call analyze_reaching(idx,g,info,include_writes=.true.)
        call build_data_graph(g,info,deps,idx)
        call analyze_loop_dependencies(idx,g,info,deps,loops)
        if (.not.allocated(loops)) error stop 'full graph rejected'
        if (size(loops)/=1) error stop 'loop count'
        if (loops(1)%status/='carried') error stop 'missing array recurrence'
        call analyze_dependencies(idx,g,partial,combined)
        if (.not.partial%loop_ready.or..not.allocated(combined)) error stop 'combined dependencies'
        if (size(combined)/=size(loops).or.size(partial%edges)/=size(deps%edges).or. &
            size(partial%nodes)/=size(deps%nodes)) error stop 'combined result sizes'
        if (any(partial%nodes%action/=deps%nodes%action).or.any(partial%nodes%barrier.neqv.deps%nodes%barrier).or. &
            any(partial%edges%source/=deps%edges%source).or.any(partial%edges%target/=deps%edges%target).or. &
            any(partial%edges%kind/=deps%edges%kind)) error stop 'combined nodes and edges'
        if (combined(1)%status/=loops(1)%status.or.size(combined(1)%carried)/=size(loops(1)%carried)) &
            error stop 'combined loop classification'
        if (any(combined(1)%carried/=loops(1)%carried)) error stop 'combined carried indices'
        e=combined(1)%carried(1)
        if (any(partial%edges(e)%axes%distance/=deps%edges(e)%axes%distance)) error stop 'combined distance'
        call build_data_graph(g,info,partial)
        if (.not.allocated(partial%nodes)) error stop 'scalar graph rejected'
        call analyze_loop_dependencies(idx,g,info,partial,loops)
        if (allocated(loops)) error stop 'scalar graph accepted'
        call analyze_reaching(idx,g,raw,include_writes=.false.)
        call build_data_graph(g,raw,partial,idx)
        call analyze_loop_dependencies(idx,g,info,partial,loops)
        if (allocated(loops)) error stop 'missing write searches'
        call build_data_graph(other,info,partial,idx)
        if (allocated(partial%nodes)) error stop 'cross-procedure graph'
        call analyze_reaching(idx,other,raw,include_writes=.true.)
        call analyze_loop_dependencies(idx,other,raw,deps,loops)
        if (allocated(loops)) error stop 'cross-procedure summary'
        call file%load_string('inputs.f90','subroutine run; integer x; x=1; end',ok)
        if (.not.ok) error stop 'revised dependency inputs'
        call idx%build(file)
        call analyze_dependencies(idx,g,partial,combined)
        if (allocated(partial%nodes).or.allocated(combined)) error stop 'stale combined analysis'
        call analyze_loop_dependencies(idx,g,info,deps,loops)
        if (allocated(loops)) error stop 'stale summary'
        call build_data_graph(g,info,partial,idx)
        if (allocated(partial%nodes)) error stop 'stale graph'
        call analyze_reaching(idx,g,raw)
        if (allocated(raw%reads)) error stop 'stale reaching'
    end subroutine

    subroutine query(s)
        integer, intent(in) :: s
        call idx%statement_effects(s,r,w)
    end subroutine

    subroutine check_distances()
        type(statement_effects) :: first
        type(distance_info) :: d
        integer :: left,right
        call distance_case('2,n','i','i-1',distance_candidate,1)
        call distance_case('2,n','i','i+1',distance_candidate,-1)
        call distance_case('2,n','i','i',distance_candidate,0)
        call distance_case('10,2,-2','i','i+4',distance_candidate,2)
        call distance_case('2,10,2','i+2','i-2',distance_candidate,2)
        call distance_case('2,10,2','i','i-1',distance_disjoint)
        call distance_case('2,6,2','i','i+6',distance_disjoint)
        call distance_case('2,6,2','i','i+4',distance_candidate,-2)
        call distance_case('6,2','i','i',distance_disjoint)
        call distance_case('2,10,0','i','i+1',distance_unknown)
        call distance_case('2,n,k','i','i+1',distance_unknown)
        call distance_case('2,n','1','1',distance_unknown)
        call distance_case('2,n','i','k',distance_unknown)
        call distance_case('2,n','i,i','i-1,i+1',distance_disjoint)
        call distance_case('2,n','i,i','i-1,i-1',distance_candidate,1)
        call file%load_string('vector.f90','program vector; integer a(20,20),x,i,j; '// &
            'do concurrent(j=10:2:-2,i=3:12); a(i,j)=1; x=a(i+2,j+2); x=a(i,j+1); x=a(i,1); end do; end',ok)
        if (.not.ok) error stop 'vector input'
        call idx%build(file)
        call query(4)
        left=r%events(find(effect_define,'a'))%subject
        first=r
        call query(5)
        right=r%events(find(effect_read,'a'))%subject
        d=iteration_distance(idx,first,left,r,right,3)
        if (d%status/=distance_candidate.or..not.d%concurrent) error stop 'concurrent candidate'
        if (size(d%axes)/=2) error stop 'concurrent axes'
        if (any(d%axes%distance/=[1,-2]).or.any(d%axes%step/=[-2,1])) error stop 'concurrent distance'
        if (idx%spelling(d%axes(1)%index_token)/='j') error stop 'header order'
        call query(6)
        right=r%events(find(effect_read,'a'))%subject
        d=iteration_distance(idx,first,left,r,right,3)
        if (d%status/=distance_disjoint) error stop 'concurrent stride'
        call query(7)
        right=r%events(find(effect_read,'a'))%subject
        d=iteration_distance(idx,first,left,r,right,3)
        if (d%status/=distance_unknown) error stop 'unmatched dimension'
        call file%load_string('triangular.f90','program triangular; integer i,j,a(30,30); '// &
            'do j=2,9; do i=j,20,2; a(i,j)=a(i-1,j-1); a(i,j)=a(i-2,j); end do; end do; end',ok)
        if (.not.ok) error stop 'triangular input'
        call idx%build(file)
        call query(5)
        left=r%events(find(effect_define,'a'))%subject
        right=r%events(find(effect_read,'a'))%subject
        d=iteration_distance(idx,r,left,r,right,4,outermost=3)
        if (d%status/=distance_unknown) error stop 'varying inner start'
        if (any(d%axes%index_delta/=[1,1]).or.d%axes(2)%known) error stop 'index delta versus distance'
        call query(6)
        left=r%events(find(effect_define,'a'))%subject
        right=r%events(find(effect_read,'a'))%subject
        d=iteration_distance(idx,r,left,r,right,4,outermost=3)
        if (d%status/=distance_candidate.or.any(d%axes%distance/=[0,1])) error stop 'same outer iteration'
        d=iteration_distance(idx,r,left,r,right,4,outermost=2)
        if (d%status/=distance_unknown) error stop 'invalid outer loop'
        call file%load_string('accumulate.f90','program accumulation; integer i,k,a(10); '// &
            'do k=1,5; do i=1,10; a(i)=a(i)+k; end do; end do; end',ok)
        if (.not.ok) error stop 'accumulation input'
        call idx%build(file)
        call query(5)
        left=r%events(find(effect_define,'a'))%subject
        right=r%events(find(effect_read,'a'))%subject
        d=iteration_distance(idx,r,left,r,right,4)
        if (d%status/=distance_candidate.or.d%axes(1)%distance/=0) error stop 'same inner iteration'
        d=iteration_distance(idx,r,left,r,right,4,outermost=3)
        if (d%status/=distance_unknown.or.d%axes(1)%constrained) error stop 'unconstrained outer loop'
    end subroutine

    subroutine distance_case(limits,lhs,rhs,status,expected)
        character(*), intent(in) :: limits,lhs,rhs
        integer, intent(in) :: status
        integer, optional, intent(in) :: expected
        type(distance_info) :: d,reverse
        integer :: left,right
        character(:), allocatable :: shape
        shape='40'
        if (index(lhs,',')/=0) shape='40,40'
        call file%load_string('distance.f90','program demo; integer a('//shape//'),i,k,n; do i='//limits// &
            '; a('//lhs//')=a('//rhs//'); end do; end',ok)
        if (.not.ok) error stop 'distance input'
        call idx%build(file)
        call query(4)
        left=r%events(find(effect_define,'a'))%subject
        right=r%events(find(effect_read,'a'))%subject
        d=iteration_distance(idx,r,left,r,right,3)
        reverse=iteration_distance(idx,r,right,r,left,3)
        if (d%status/=status.or.reverse%status/=status) then
            print *,limits,' ',lhs,' ',rhs,d%status,reverse%status
            error stop 'distance status'
        end if
        if (.not.present(expected)) return
        if (d%concurrent.or.size(d%axes)/=1) error stop 'counted distance'
        if (d%axes(1)%distance/=expected.or.reverse%axes(1)%distance/=-expected) error stop 'signed distance'
    end subroutine

    subroutine check_iteration_overlap()
        type(statement_effects) :: write_site
        type(distance_info) :: d
        integer :: left,right,k,expected
        call file%load_string('pairs.f90','program pairs; integer a(10,10),i,j,x; '// &
            'do j=2,9; do i=2,9; a(i,j)=1; x=a(i,j); x=a(i-1,j); x=a(i,j+1); '// &
            'x=a(j,i); end do; do i=2,9; x=a(i,j); end do; end do; '// &
            'do concurrent(i=2:9,j=2:9); a(i,j)=1; x=a(i,j); x=a(i+1,j); end do; end',ok)
        if (.not.ok) error stop 'iteration input'
        call idx%build(file)
        call query(5)
        left=r%events(find(effect_define,'a'))%subject
        write_site=r
        do k=6,9
            call query(k)
            right=r%events(find(effect_read,'a'))%subject
            select case(k)
            case(6)
                expected=overlap_shared
            case(7,8)
                expected=overlap_disjoint
            case(9)
                expected=overlap_unknown
            end select
            if (iteration_overlap(idx,write_site,left,r,right,4)/=expected) error stop 'inner iteration'
            if (iteration_overlap(idx,r,right,write_site,left,4)/=expected) error stop 'reversed pair'
            d=iteration_distance(idx,write_site,left,r,right,4,outermost=3)
            if (k==9) then
                if (d%status/=distance_unknown) error stop 'permuted axes'
            else
                if (d%status/=distance_candidate) error stop 'nest candidate'
                if (any(d%axes%opening/=[3,4])) error stop 'nest order'
                if (any(d%axes%distance/=[merge(-1,0,k==8),merge(1,0,k==7)])) error stop 'nest distance'
            end if
            if (k==8) then
                d=iteration_distance(idx,write_site,left,r,right,4)
                if (d%status/=distance_disjoint) error stop 'fixed outer index'
            end if
            expected=merge(overlap_disjoint,overlap_unknown,k==8)
            if (iteration_overlap(idx,write_site,left,r,right,3)/=expected) error stop 'outer iteration'
        end do
        call query(12)
        right=r%events(find(effect_read,'a'))%subject
        do k=3,4
            if (iteration_overlap(idx,write_site,left,r,right,k)/=overlap_unknown) error stop 'sibling loops'
        end do
        call query(16)
        left=r%events(find(effect_define,'a'))%subject
        write_site=r
        do k=17,18
            call query(k)
            right=r%events(find(effect_read,'a'))%subject
            expected=merge(overlap_shared,overlap_disjoint,k==17)
            if (iteration_overlap(idx,write_site,left,r,right,15)/=expected) error stop 'concurrent pair'
            if (iteration_overlap(idx,write_site,left,r,right,16)/=overlap_unknown) error stop 'non-loop'
            if (iteration_overlap(idx,write_site,0,r,right,15)/=overlap_unknown) error stop 'invalid subject'
        end do
        call file%load_string('other.f90','program other; integer a(10),i,x; do i=1,10; '// &
            'a(1:9:2)=1; x=sum(a(2:10:2)); x=sum(a(3:7)); end do; end',ok)
        if (.not.ok) error stop 'other input'
        call idx%build(file)
        call query(4)
        left=r%events(find(effect_define,'a'))%subject
        write_site=r
        do k=5,6
            call query(k)
            right=r%events(find(effect_read,'a'))%subject
            expected=merge(overlap_disjoint,overlap_shared,k==5)
            if (iteration_overlap(idx,write_site,left,r,right,3)/=expected) error stop 'section pair'
        end do
        call file%load_string('changed.f90','program other; integer a(10),i,x; do i=1,10; x=a(3); end do; end',ok)
        if (.not.ok) error stop 'changed input'
        call idx%build(file)
        call query(4)
        right=r%events(find(effect_read,'a'))%subject
        if (iteration_overlap(idx,write_site,left,r,right,3)/=overlap_unknown) error stop 'different snapshots'
    end subroutine

    subroutine check_indices(s,expected)
        integer, intent(in) :: s,expected
        integer :: left,right
        call query(s)
        left=find(effect_define,'a')
        right=find(effect_read,'a')
        if (overlap(idx,r,r%events(left)%subject,r%events(right)%subject)/=expected) then
            print *, 'statement',s,'openings',r%selections(:r%nselections)%loop_opening
            error stop 'loop-relative overlap'
        end if
    end subroutine

    subroutine check_mask(op,name,depth,guard,masked)
        integer, intent(in) :: op,depth,guard
        character(*), intent(in) :: name
        logical, intent(in) :: masked
        integer :: k
        k=find(op,name)
        associate(e=>r%events(k))
            if (e%depth/=depth.or.e%guard/=guard.or.(e%masked.neqv.masked)) then
                print *,r%statement,name,e%depth,e%guard,e%masked
                error stop 'WHERE evaluation'
            end if
        end associate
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
