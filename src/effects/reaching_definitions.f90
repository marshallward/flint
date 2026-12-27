! Demand-driven reaching definitions for direct scalar reads. Action IDs
! distinguish the test and assignment of a single-line IF.
module reaching_definitions
    use control_flow, only: flow_graph, reachable
    use flint_semantics, only: semantic_index, statement_effects, effect_workspace
    use flint_effects, only: effect_read, effect_define, evidence_direct, phase_iteration
    use flint_effects, only: effect_shape, effect_presence, effect_allocation, effect_association, &
        effect_type, effect_length, effect_invoke, evidence_intrinsic
    use declared_types, only: is_constant, is_pointer, is_target, is_allocatable
    use flint_statements, only: stmt_assignment, stmt_do, stmt_continue, stmt_entry, stmt_if_stmt, &
        stmt_equivalence, stmt_common, stmt_volatile, stmt_asynchronous
    use declarations, only: attr_volatile, attr_asynchronous
    implicit none
    private
    public :: reaching_info, reaching_read, analyze_reaching

    type reaching_read
        integer :: action=0, token=0, declaration=0
        integer, allocatable :: definitions(:)
        logical :: entry=.false., unknown=.false.
    end type
    type reaching_info
        type(reaching_read), allocatable :: reads(:)
        integer, allocatable :: barriers(:)
    end type
contains
    ! idx and g must use the same expanded token and statement numbering.
    subroutine analyze_reaching(idx,g,info)
        type(semantic_index), intent(inout) :: idx
        type(flow_graph), intent(in) :: g
        type(reaching_info), intent(out) :: info
        type(statement_effects) :: r
        type(effect_workspace) :: work
        type(reaching_read), allocatable :: reads(:),more(:)
        integer, allocatable :: pred(:),link(:),block(:),writer(:),stack(:),seen(:),found(:)
        logical, allocatable :: barrier(:)
        integer :: n,m,a,b,e,i,s,t,count,last,top
        logical :: unsafe

        if (allocated(g%problem)) return
        n=size(g%blocks)
        if (g%blocks(n)%kind=='unresolved'.and.g%blocks(n)%reach==reachable) return
        m=size(g%actions)
        allocate(pred(n),link(size(g%edges)),block(m),writer(m),seen(m),found(m),source=0)
        allocate(stack(m),reads(16))
        allocate(barrier(m),source=.false.)
        do e=1,size(g%edges)
            if (g%blocks(g%edges(e)%source)%reach/=reachable) cycle
            b=g%edges(e)%target
            link(e)=pred(b)
            pred(b)=e
        end do
        unsafe=.false.
        do i=1,ubound(idx%items,1)
            associate(st=>idx%items(i))
                if (any(st%kind==[stmt_equivalence,stmt_common,stmt_volatile,stmt_asynchronous])) unsafe=.true.
                if (allocated(st%decl)) then
                    if (st%decl%has(attr_volatile).or.st%decl%has(attr_asynchronous)) unsafe=.true.
                end if
            end associate
        end do
        count=0
        last=0
        do b=2,n
            if (g%blocks(b)%reach/=reachable.or.g%blocks(b)%first==0) cycle
            do a=g%blocks(b)%first,g%blocks(b)%last
                block(a)=b
                s=g%actions(a)%statement
                if (s/=last) call idx%statement_effects(s,r,work)
                last=s
                call collect()
            end do
        end do
        info%barriers=pack([(i,i=1,m)],barrier)
        do i=1,count
            call trace(reads(i),i)
        end do
        info%reads=reads(:count)
    contains
        subroutine collect()
            integer :: j,kind
            kind=g%actions(a)%kind
            if (kind==stmt_continue.or.kind==stmt_entry) return
            barrier(a)=r%gaps/=0
            if (kind==stmt_if_stmt.and.r%condition_gaps>=0) barrier(a)=r%condition_gaps/=0
            do j=1,r%count
                associate(ev=>r%events(j))
                    ! A guarded event belongs to the taken action, even
                    ! if it has no token (e.g. an implicit call effect).
                    if (kind==stmt_if_stmt.and.ev%guard==s) cycle
                    if (any(ev%operation==[effect_shape,effect_presence,effect_allocation,effect_association, &
                        effect_type,effect_length])) cycle
                    if (ev%operation==effect_invoke.and.ev%evidence==evidence_intrinsic) cycle
                    if (ev%subject==0) then
                        barrier(a)=.true.
                        cycle
                    end if
                    associate(obj=>r%subjects(ev%subject))
                        if (obj%token<g%actions(a)%first.or.obj%token>g%actions(a)%last) then
                            if (idx%items(s)%kind/=stmt_if_stmt.or.obj%token==0) barrier(a)=.true.
                            cycle
                        end if
                        ! The DO header represents both initialization and increment.
                        if (kind==stmt_do.and.ev%phase==phase_iteration) cycle
                        if (ev%operation/=effect_read.and.ev%operation/=effect_define) then
                            barrier(a)=.true.
                            cycle
                        end if
                        t=obj%root%declaration_token
                        if (iand(obj%root%attributes,is_constant)/=0) cycle
                        if (t==0.or.obj%root%object_slot/=0.or.obj%selected.or.obj%indirect.or.obj%rank/=0.or.obj%alias/=0.or. &
                            obj%storage_group/=0.or.obj%image/=0.or.obj%locality/=0.or. &
                            iand(obj%root%attributes,is_target+is_pointer+is_allocatable)/=0.or. &
                            ev%evidence/=evidence_direct.or.ev%possible.or.ev%masked) then
                            ! A read outside our scalar domain is not a
                            ! write. Independent effect gaps still apply.
                            if (ev%operation==effect_define) barrier(a)=.true.
                            cycle
                        end if
                        if (ev%operation==effect_define) then
                            if ((kind==stmt_assignment.or.kind==stmt_do).and.writer(a)==0) then
                                writer(a)=t
                            else
                                barrier(a)=.true.
                            end if
                        else
                            if (count==size(reads)) then
                                allocate(more(2*count))
                                more(:count)=reads
                                call move_alloc(more,reads)
                            end if
                            count=count+1
                            reads(count)%action=a
                            reads(count)%token=obj%token
                            reads(count)%declaration=t
                        end if
                    end associate
                end associate
            end do
        end subroutine

        ! Start BEFORE the read's action. A loop can lead back to the
        ! very same assignment, this time on the preceding iteration.
        subroutine trace(read,id)
            type(reaching_read), intent(inout) :: read
            integer, intent(in) :: id
            integer :: k
            top=0
            read%unknown=unsafe.or.barrier(read%action)
            call predecessors(read,id,read%action,.true.)
            do while(top>0)
                k=stack(top)
                top=top-1
                if (writer(k)==read%declaration) then
                    found(k)=id
                    ! A definite intrinsic assignment replaces its old
                    ! destination even if evaluating the RHS has gaps.
                    cycle
                end if
                if (barrier(k)) read%unknown=.true.
                call predecessors(read,id,k,.false.)
            end do
            read%definitions=pack([(k,k=1,m)],found==id)
        end subroutine

        subroutine predecessors(read,id,action,initial)
            type(reaching_read), intent(inout) :: read
            integer, intent(in) :: id,action
            logical, intent(in) :: initial
            integer :: owner,edge,p
            owner=block(action)
            if (action>g%blocks(owner)%first) then
                call push(action-1,id)
                return
            end if
            edge=pred(owner)
            do while(edge/=0)
                ! Counted DO bounds are evaluated on entry only. WHILE
                ! tests, in contrast, read again on every iteration.
                if (initial.and.g%actions(action)%kind==stmt_do.and.writer(action)/=0) then
                    if (g%edges(edge)%kind=='back'.or.g%edges(edge)%kind=='cycle') then
                        edge=link(edge)
                        cycle
                    end if
                end if
                p=g%edges(edge)%source
                if (p==1) then
                    read%entry=.true.
                else
                    call push(g%blocks(p)%last,id)
                end if
                edge=link(edge)
            end do
        end subroutine

        subroutine push(action,id)
            integer, intent(in) :: action,id
            if (seen(action)==id) return
            seen(action)=id
            top=top+1
            stack(top)=action
        end subroutine
    end subroutine
end module reaching_definitions
