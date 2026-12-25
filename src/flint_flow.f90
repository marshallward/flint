! Two optional consumers of statement effects. The file summary retains
! operation sets, never expression trees. Flow is local to one basic block.
module flint_flow
    use flint_semantics, only: semantic_index, effect_workspace, statement_effects
    use flint_effects, only: effect_read, effect_define, effect_associate, effect_target, effect_invoke, gap_alias, &
        evidence_direct, evidence_interface, phase_body
    use flint_effects, only: subscript_range, select_component, select_index, select_range
    use flint_effects, only: locality_shared
    use declarations, only: attr_volatile, attr_asynchronous, span
    use declared_types, only: is_dummy, argument_lists, same_name
    use flint_statements, only: stmt_assignment, stmt_if_stmt, stmt_program, stmt_function, stmt_subroutine, stmt_interface, &
        stmt_block, stmt_end, stmt_contains, stmt_empty, stmt_equivalence, stmt_common, stmt_volatile, stmt_asynchronous
    implicit none
    private
    public :: procedure_summary, dummy_effects, summarize, propagate, flow_cursor
    public :: overlap
    integer, parameter, public :: overlap_unknown=0, overlap_disjoint=1, overlap_shared=2
    type dummy_effects
        integer :: declaration=0, direct=0, reachable=0, selected=0
    end type
    type forwarding
        integer :: from,to,callee
        logical :: selected
    end type
    type procedure_summary
        integer :: opening=0, owner=0, direct=0, reachable=0, gaps=0
        integer, allocatable :: callees(:)
        type(dummy_effects), allocatable :: arguments(:)
        type(forwarding), allocatable, private :: links(:)
        integer, private :: nlinks=0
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
        type(subscript_range), allocatable, private :: extent(:)
    contains
        procedure :: advance
        procedure :: reset
    end type
contains
    ! Compare two designators in one statement, before application of
    ! masks. Distinct names alone do not disprove storage association.
    integer function overlap(idx,r,left,right) result(answer)
        type(semantic_index), intent(in) :: idx
        type(statement_effects), intent(in) :: r
        integer, intent(in) :: left,right
        integer :: i,j,k,relation
        logical :: uncertain
        answer=overlap_unknown
        if (min(left,right)<1.or.max(left,right)>r%nsubjects) return
        associate(a=>r%subjects(left),b=>r%subjects(right))
            if (a%construct/=b%construct.or.a%local_token/=b%local_token) return
            if (a%indirect.or.b%indirect.or.a%image/=0.or.b%image/=0) return
            if (a%root%object_owner/=0) then
                if (a%root%object_owner/=b%root%object_owner.or.a%root%object_slot/=b%root%object_slot) return
            else
                if (a%root%declaration_token==0.or.a%root%declaration_token/=b%root%declaration_token) return
            end if
            do k=a%first,a%last
                if (r%selections(k)%bounds%empty()) then
                    answer=overlap_disjoint
                    return
                end if
            end do
            do k=b%first,b%last
                if (r%selections(k)%bounds%empty()) then
                    answer=overlap_disjoint
                    return
                end if
            end do
            uncertain=.false.
            i=a%first
            j=b%first
            do while(i<=a%last.and.j<=b%last)
                associate(x=>r%selections(i),y=>r%selections(j))
                    if (x%kind==select_component.or.y%kind==select_component) then
                        if (x%kind/=y%kind) return
                        associate(v=>idx%context)
                            if (.not.same_name(v%text,v%lo,v%hi,v%hash,x%tokens%first,y%tokens%first)) then
                                answer=overlap_disjoint
                                return
                            end if
                        end associate
                    else
                        relation=intersection(x%bounds,y%bounds)
                        if (relation==overlap_disjoint) then
                            answer=relation
                            return
                        end if
                        if (relation==overlap_unknown) uncertain=.true.
                    end if
                end associate
                i=i+1
                j=j+1
            end do
            if (uncertain) return
            do k=i,a%last
                if (r%selections(k)%bounds%stride==0) return
            end do
            do k=j,b%last
                if (r%selections(k)%bounds%stride==0) return
            end do
            ! Two whole arrays can both be empty. An explicit nonempty
            ! selection or a scalar provides a witness.
            if (a%rank/=0.and.b%rank/=0.and.a%last<a%first.and.b%last<b%first) return
            answer=overlap_shared
        end associate
    end function

    ! A zero stride here denotes a whole object. Unknown selections
    ! never enter the cursor. Section aliases are used as a whole;
    ! remapping their further subscripts requires lower-bound evidence.
    logical function covers(written,read) result(yes)
        type(subscript_range), intent(in) :: written,read
        integer :: last,step
        yes=written%stride==0
        if (yes.or.read%stride==0) return
        if (written%empty().or.read%empty()) return
        last=read%lower+((read%upper-read%lower)/read%stride)*read%stride
        if (min(read%lower,last)<min(written%lower,written%upper)) return
        if (max(read%lower,last)>max(written%lower,written%upper)) return
        step=abs(written%stride)
        if (mod(read%lower-written%lower,step)/=0) return
        yes=last==read%lower.or.mod(read%stride,step)==0
    end function

    ! Normalize each finite progression to increasing order. Test the
    ! sparser progression first and bound work for large, unequal strides.
    recursive integer function intersection(a,b) result(answer)
        type(subscript_range), intent(in) :: a,b
        integer :: x,y,dx,dy,limit,k
        answer=overlap_unknown
        if (a%stride==0.or.b%stride==0) return
        answer=overlap_disjoint
        if (a%empty().or.b%empty()) return
        dx=abs(a%stride)
        dy=abs(b%stride)
        if (dx<dy) then
            answer=intersection(b,a)
            return
        end if
        x=min(a%lower,a%upper)
        y=min(b%lower,b%upper)
        limit=min(max(a%lower,a%upper),max(b%lower,b%upper))
        x=max(x,y)
        if (x>limit) return
        x=x+modulo(a%lower-x,dx)
        if (x>limit) return
        do k=1,64
            if (modulo(x-b%lower,dy)==0) then
                answer=overlap_shared
                return
            end if
            if (mod(dx,dy)==0.or.limit-x<dx) return
            x=x+dx
        end do
        answer=overlap_unknown
    end function

    ! Resolve dummy names once, at declarations in the owning scope.
    ! A host dummy or a BLOCK-local shadow cannot take the same slot
    ! merely because it has the same spelling.
    subroutine dummy_index(idx,unit,units,slots)
        type(semantic_index), intent(in) :: idx
        integer, intent(in) :: unit(0:)
        type(procedure_summary), intent(inout) :: units(:)
        integer, allocatable, intent(out) :: slots(:)
        type(span), allocatable :: lists(:)
        integer :: s,u,i,j,d,t,n
        associate(v=>idx%context)
            allocate(slots(0:size(v%hash)),source=0)
            call argument_lists(v%text,v%lo,v%hi,v%stmt,idx%scopes,lists)
            do u=1,size(units)
                associate(a=>lists(units(u)%opening))
                    n=(a%last-a%first+2)/2
                    if (a%first==0) n=0
                    allocate(units(u)%arguments(n))
                end associate
            end do
            do s=1,size(v%stmt)-1
                if (.not.allocated(idx%scopes(s)%decl)) cycle
                u=unit(idx%scopes(s)%scope)
                if (u==0) cycle
                associate(a=>lists(units(u)%opening),decl=>idx%scopes(s)%decl)
                    if (a%first==0) cycle
                    do i=1,size(decl%entities)
                        t=decl%entities(i)%tokens%first
                        if (t==0) cycle
                        do j=a%first,a%last,2
                            if (.not.same_name(v%text,v%lo,v%hi,v%hash,t,j)) cycle
                            d=(j-a%first)/2+1
                            slots(t)=d
                            units(u)%arguments(d)%declaration=t
                            exit
                        end do
                    end do
                end associate
            end do
        end associate
    end subroutine

    subroutine project_arguments(r,summary,slots,unit)
        type(statement_effects), intent(in) :: r
        type(procedure_summary), intent(inout) :: summary
        integer, intent(in) :: slots(0:),unit(0:)
        integer :: i,t,d,v
        type(forwarding), allocatable :: more(:)
        do i=1,r%count
            associate(e=>r%events(i))
                if (e%subject==0) cycle
                ! Intent grants permission. Only propagate effects observed
                ! in a body or imposed by argument evaluation and entry.
                if (e%evidence==evidence_interface.and.e%phase==phase_body) cycle
                associate(o=>r%subjects(e%subject))
                    if (o%locality/=0.and.o%locality/=locality_shared) cycle
                    t=o%root%declaration_token
                    d=slots(t)
                    if (d==0.or.d>size(summary%arguments)) cycle
                    associate(arg=>summary%arguments(d))
                        if (arg%declaration/=t) cycle
                        arg%direct=ibset(arg%direct,e%operation)
                        if (o%selected.or.e%masked) arg%selected=ibset(arg%selected,e%operation)
                    end associate
                end associate
            end associate
        end do
        do i=1,r%nsubjects
            associate(o=>r%subjects(i))
                if (o%locality/=0.and.o%locality/=locality_shared) cycle
                if (o%dummy==0.or.o%by_value.or.o%callee==0) cycle
                t=o%root%declaration_token
                d=slots(t)
                if (d==0.or.d>size(summary%arguments)) cycle
                if (summary%arguments(d)%declaration/=t) cycle
                if (o%indirect.or.o%image/=0) then
                    summary%gaps=ior(summary%gaps,gap_alias)
                    cycle
                end if
                v=o%callee
                if (summary%owner==0) then
                    if (v>ubound(unit,1)) cycle
                    v=unit(v)
                end if
                if (v==0) cycle
                if (.not.allocated(summary%links)) allocate(summary%links(4))
                if (summary%nlinks==size(summary%links)) then
                    allocate(more(2*summary%nlinks))
                    more(:summary%nlinks)=summary%links
                    call move_alloc(more,summary%links)
                end if
                summary%nlinks=summary%nlinks+1
                summary%links(summary%nlinks)=forwarding(d,o%dummy,v,o%selected)
            end associate
        end do
    end subroutine

    subroutine summarize(idx,units)
        type(semantic_index), intent(in) :: idx
        type(procedure_summary), allocatable, intent(out) :: units(:)
        type(effect_workspace) :: work
        type(statement_effects) :: r
        type(call_edge), allocatable :: edges(:),more(:)
        integer, allocatable :: unit(:),slots(:)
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
        call dummy_index(idx,unit,units,slots)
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
            if (size(units(u)%arguments)>0) call project_arguments(r,units(u),slots,unit)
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
            units(i)%arguments%reachable=units(i)%arguments%direct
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
        call closure(units,edges(:n),position)
    end subroutine

    ! Monotone union also handles recursive groups. A known operation
    ! in a callee does not discharge the caller's unknown-body gap:
    ! other storage and unmodeled operations can still escape.
    subroutine closure(units,edges,position)
        type(procedure_summary), intent(inout) :: units(:)
        type(call_edge), intent(in) :: edges(:)
        integer, optional, intent(in) :: position(:)
        integer :: i,u,v,old,missing,ops,parts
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
            do u=1,size(units)
                do i=1,units(u)%nlinks
                    associate(link=>units(u)%links(i))
                        v=link%callee
                        if (present(position)) then
                            if (v>size(position)) cycle
                            v=position(v)
                            if (v==0) cycle
                        end if
                        if (link%to>size(units(v)%arguments)) cycle
                        ops=units(v)%arguments(link%to)%reachable
                        parts=units(v)%arguments(link%to)%selected
                        if (link%selected) parts=ops
                        associate(arg=>units(u)%arguments(link%from))
                            old=arg%reachable
                            missing=arg%selected
                            arg%reachable=ior(old,ops)
                            arg%selected=ior(missing,parts)
                            if (old/=arg%reachable.or.missing/=arg%selected) changed=.true.
                        end associate
                    end associate
                end do
            end do
        end do
    end subroutine

    subroutine reset(self)
        class(flow_cursor), intent(inout) :: self
        if (allocated(self%writer)) deallocate(self%writer,self%association,self%established,self%extent)
        self%last=0
        self%barrier=0
        self%unsafe=.false.
    end subroutine

    subroutine advance(self,idx,r)
        class(flow_cursor), intent(inout) :: self
        type(semantic_index), intent(in) :: idx
        type(statement_effects), intent(in) :: r
        integer :: s,current,shift,i,t,dest,ptr,target,n
        type(subscript_range) :: part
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
            allocate(self%extent(idx%count()))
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
        self%extent(s)=subscript_range()
        ! Validate the complete statement before publishing any edges.
        do i=1,r%count
            associate(e=>r%events(i))
                if (e%possible.or.e%subject==0.or.e%evidence/=evidence_direct) goto 100
                if (e%guard/=0.and.(.not.guarded.or.e%guard/=current)) goto 100
                associate(o=>r%subjects(e%subject))
                    t=o%root%declaration_token
                    if (o%image/=0.or.t==0.or.o%root%object_slot/=0) goto 100
                    if (iand(o%root%attributes,is_dummy)/=0) goto 100
                    part=subscript_range()
                    if (o%selected) then
                        if (o%last/=o%first.or.o%indirect) goto 100
                        associate(step=>r%selections(o%first))
                            if (step%kind/=select_index.and.step%kind/=select_range) goto 100
                            part=step%bounds
                        end associate
                        if (part%stride==0.or.part%empty()) goto 100
                    end if
                    if (o%indirect.and.e%operation/=effect_associate) then
                        if (self%established(t)<=self%barrier) goto 100
                        part=self%extent(self%established(t))
                        t=self%association(t)
                    end if
                    select case(e%operation)
                    case(effect_associate)
                        ptr=t
                    case(effect_target)
                        target=t
                        self%extent(s)=part
                    case(effect_define)
                        dest=t
                        self%extent(s)=part
                    case(effect_read)
                        if (self%writer(t)>self%barrier) then
                            if (covers(self%extent(self%writer(t)),part)) self%previous(i)=self%writer(t)
                        end if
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
                self%established(ptr)=0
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
