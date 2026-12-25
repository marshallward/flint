! Two optional consumers of statement effects. The file summary retains
! operation sets, never expression trees. Flow is local to one basic block.
module flint_flow
    use flint_semantics, only: semantic_index, effect_workspace, statement_effects
    use flint_effects, only: effect_read, effect_define, effect_associate, effect_target, effect_invoke, gap_alias, &
        evidence_direct
    use declarations, only: attr_volatile, attr_asynchronous
    use declared_types, only: is_dummy
    use flint_statements, only: stmt_assignment, stmt_if_stmt, stmt_program, stmt_function, stmt_subroutine, stmt_interface, &
        stmt_block, stmt_end, stmt_contains, stmt_empty, stmt_equivalence, stmt_common, stmt_volatile, stmt_asynchronous
    implicit none
    private
    public :: procedure_summary, summarize, propagate, flow_cursor
    type procedure_summary
        integer :: opening=0, owner=0, direct=0, reachable=0, gaps=0
        integer, allocatable :: callees(:)
    end type
    type call_edge
        integer :: caller,callee
    end type
    type flow_cursor
        ! previous(:count) parallels the supplied result's events.
        integer, allocatable :: previous(:)
        integer, private :: last=0, barrier=0
        logical, private :: unsafe=.false.
        integer, allocatable, private :: writer(:), association(:), established(:)
    contains
        procedure :: advance
        procedure :: reset
    end type
contains
    subroutine summarize(idx,units)
        type(semantic_index), intent(in) :: idx
        type(procedure_summary), allocatable, intent(out) :: units(:)
        type(effect_workspace) :: work
        type(statement_effects) :: r
        type(call_edge), allocatable :: edges(:),more(:)
        integer, allocatable :: unit(:)
        integer :: i,j,n,s,u,v,current,shift,ne
        integer, allocatable :: degree(:)
        allocate(unit(0:ubound(idx%scopes,1)),source=0)
        n=0
        do i=1,ubound(unit,1)
            select case(idx%scopes(i)%kind)
            case(stmt_program,stmt_function,stmt_subroutine)
                if (idx%scopes(idx%scopes(i)%scope)%kind==stmt_interface) cycle
                n=n+1
                unit(i)=n
            end select
        end do
        allocate(units(n),edges(16))
        allocate(degree(n),source=0)
        ne=0
        do i=1,ubound(unit,1)
            u=unit(i)
            if (u==0) cycle
            units(u)%opening=i
            if (associated(idx%lookup)) units(u)%owner=idx%lookup%scope_owner(idx%context,i)
        end do
        do s=1,idx%count()
            call idx%translate(s,current,shift)
            i=idx%scopes(current)%scope
            do while(i>0)
                if (idx%scopes(i)%kind/=stmt_block) exit
                i=idx%scopes(i)%scope
            end do
            u=unit(i)
            if (u==0) cycle
            select case(idx%items(s)%kind)
            case(stmt_end,stmt_contains,stmt_empty,stmt_function,stmt_subroutine)
                cycle
            end select
            call idx%statement_effects(s,r,work)
            units(u)%gaps=ior(units(u)%gaps,r%gaps)
            do j=1,r%count
                associate(e=>r%events(j))
                    units(u)%direct=ibset(units(u)%direct,e%operation)
                    if (e%operation/=effect_invoke.or.e%subject==0) cycle
                    associate(b=>r%subjects(e%subject)%root)
                        if (associated(idx%lookup)) then
                            v=max(b%project_function,b%project_subroutine)
                        else
                            v=unit(max(b%local_function,b%local_subroutine))
                        end if
                    end associate
                    if (v==0) cycle
                    if (ne==size(edges)) then
                        allocate(more(2*ne))
                        more(:ne)=edges
                        call move_alloc(more,edges)
                    end if
                    ne=ne+1
                    edges(ne)=call_edge(u,v)
                    degree(u)=degree(u)+1
                end associate
            end do
        end do
        do i=1,n
            allocate(units(i)%callees(degree(i)))
        end do
        degree=0
        do i=1,ne
            u=edges(i)%caller
            degree(u)=degree(u)+1
            units(u)%callees(degree(u))=edges(i)%callee
        end do
        units%reachable=units%direct
        if (.not.associated(idx%lookup)) call closure(units,edges(:ne))
    end subroutine

    ! Combine summaries captured under the same link. No borrowed source
    ! or selected reader is needed once the edges have been collected.
    subroutine propagate(units)
        type(procedure_summary), intent(inout) :: units(:)
        type(call_edge), allocatable :: edges(:)
        integer, allocatable :: position(:)
        integer :: i,j,t,n
        if (size(units)==0) return
        allocate(position(maxval(units%owner)),source=0)
        n=0
        do i=1,size(units)
            t=units(i)%owner
            if (t==0) error stop 'propagate requires linked summaries'
            if (position(t)/=0) error stop 'duplicate procedure summary'
            position(t)=i
            n=n+size(units(i)%callees)
        end do
        allocate(edges(n))
        n=0
        do i=1,size(units)
            do j=1,size(units(i)%callees)
                t=units(i)%callees(j)
                if (t>size(position)) cycle
                if (position(t)==0) cycle
                n=n+1
                edges(n)=call_edge(i,position(t))
            end do
        end do
        call closure(units,edges(:n))
    end subroutine

    ! Monotone union also handles recursive groups. A known operation
    ! in a callee does not discharge the caller's unknown-body gap:
    ! this projection has no per-dummy or escaping storage identities.
    subroutine closure(units,edges)
        type(procedure_summary), intent(inout) :: units(:)
        type(call_edge), intent(in) :: edges(:)
        integer :: i,u,v,old,missing
        logical :: changed
        changed=.true.
        do while(changed)
            changed=.false.
            do i=1,size(edges)
                u=edges(i)%caller
                v=edges(i)%callee
                old=units(u)%reachable
                missing=units(u)%gaps
                units(u)%reachable=ior(old,units(v)%reachable)
                units(u)%gaps=ior(missing,units(v)%gaps)
                if (old/=units(u)%reachable.or.missing/=units(u)%gaps) changed=.true.
            end do
        end do
    end subroutine

    subroutine reset(self)
        class(flow_cursor), intent(inout) :: self
        if (allocated(self%writer)) deallocate(self%writer,self%association,self%established)
        self%last=0
        self%barrier=0
        self%unsafe=.false.
    end subroutine

    subroutine advance(self,idx,r)
        class(flow_cursor), intent(inout) :: self
        type(semantic_index), intent(in) :: idx
        type(statement_effects), intent(in) :: r
        integer :: s,current,shift,i,t,dest,ptr,target,n
        logical :: guarded
        s=r%statement
        call idx%translate(s,current,shift)
        if (current/=self%last+1) call self%reset()
        self%last=current
        if (allocated(self%previous)) then
            if (size(self%previous)<r%count) deallocate(self%previous)
        end if
        if (.not.allocated(self%previous)) allocate(self%previous(max(8,r%count*2)))
        self%previous(:r%count)=0
        guarded=idx%items(s)%kind==stmt_if_stmt.and.idx%items(s)%action_kind==stmt_assignment
        if ((idx%items(s)%kind/=stmt_assignment.and..not.guarded).or.iand(r%gaps,not(gap_alias))/=0.or. &
            idx%scopes(current)%code/=idx%context%stmt(current)+1) then
            self%barrier=s
            return
        end if
        if (.not.allocated(self%writer)) then
            n=size(idx%context%hash)
            allocate(self%writer(n),self%association(n),self%established(n),source=0)
            ! Until storage groups and asynchronous changes are modeled,
            ! suppress edges in views with these sources of interference.
            do i=1,ubound(idx%scopes,1)
                associate(st=>idx%scopes(i))
                    select case(st%kind)
                    case(stmt_equivalence,stmt_common,stmt_volatile,stmt_asynchronous)
                        self%unsafe=.true.
                    end select
                    if (allocated(st%decl)) then
                        if (st%decl%has(attr_volatile).or.st%decl%has(attr_asynchronous)) self%unsafe=.true.
                    end if
                end associate
            end do
        end if
        if (self%unsafe) return
        ptr=0
        target=0
        dest=0
        ! Validate the complete statement before publishing any edges.
        do i=1,r%count
            associate(e=>r%events(i))
                if (e%possible.or.e%subject==0.or.e%evidence/=evidence_direct) goto 100
                if (e%guard/=0.and.(.not.guarded.or.e%guard/=current)) goto 100
                associate(o=>r%subjects(e%subject))
                    t=o%root%declaration_token
                    if (o%selected.or.o%alias/=0.or.o%image/=0.or.t==0.or.o%root%object_slot/=0) goto 100
                    if (iand(o%root%attributes,is_dummy)/=0) goto 100
                    if (o%indirect.and.e%operation/=effect_associate) then
                        if (self%established(t)<=self%barrier) goto 100
                        t=self%association(t)
                    end if
                    select case(e%operation)
                    case(effect_associate)
                        ptr=t
                    case(effect_target)
                        target=t
                    case(effect_define)
                        dest=t
                    case(effect_read)
                        if (self%writer(t)>self%barrier) self%previous(i)=self%writer(t)
                    case default
                        goto 100
                    end select
                end associate
            end associate
        end do
        ! Merge the taken and skipped paths of a single-line IF. A
        ! changed destination has no unique writer at the join. Other
        ! definitions survive, including an unchanged pointer target.
        if (ptr/=0.and.target/=0) then
            if (guarded) then
                if (self%association(ptr)/=target) self%established(ptr)=0
            else
                self%association(ptr)=target
                self%established(ptr)=s
            end if
        else if (dest/=0) then
            self%writer(dest)=merge(0,s,guarded)
        else
            goto 100
        end if
        return
100     self%previous(:r%count)=0
        self%barrier=s
    end subroutine
end module
