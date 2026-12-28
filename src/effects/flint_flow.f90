! Two optional consumers of statement effects. The file summary retains
! operation sets, never expression trees. Flow also handles structured IF joins.
module flint_flow
    use flint_semantics, only: semantic_index, effect_workspace, statement_effects
    use flint_effects, only: effect_read, effect_define, effect_associate, effect_target, effect_invoke, gap_alias, &
        evidence_direct, evidence_interface, phase_body,phase_initial
    use flint_effects, only: subscript_range, effect_selection, select_component, select_index, select_range
    use flint_effects, only: locality_shared, condition_true, condition_false
    use flint_effects, only: loop_iteration, concurrent_iteration
    use flint_roles, only: role_mask
    use loop_distances, only: distance_info, distance_axis, distance_unknown, distance_disjoint, &
        distance_candidate, read_axes, constrain, solve_distances
    use flint_effects, only: effect_pending, effect_wait, effect_undefine, gap_io
    use flint_statements, only: stmt_read, stmt_write, stmt_wait
    use flint_statements, only: stmt_if, stmt_branch, stmt_end_construct, stmt_do
    use declarations, only: attr_volatile, attr_asynchronous, span, same_name
    use declared_types, only: is_dummy, is_constant, argument_lists
    use flint_statements, only: stmt_module, stmt_submodule
    use flint_statements, only: stmt_assignment, stmt_if_stmt, stmt_program, stmt_function, stmt_subroutine, stmt_interface, &
        stmt_block, stmt_contains, stmt_empty, stmt_equivalence, stmt_common, stmt_volatile, stmt_asynchronous
    implicit none
    private
    public :: procedure_summary, dummy_effects, storage_effects, summarize, propagate, flow_cursor
    public :: overlap, iteration_overlap
    public :: iteration_distance, distance_info, distance_axis, distance_unknown, distance_disjoint, distance_candidate
    public :: transfer_cursor
    integer, parameter, public :: overlap_unknown=0, overlap_disjoint=1, overlap_shared=2
    type dummy_effects
        integer :: declaration=0, direct=0, reachable=0, selected=0
    end type
    type storage_effects
        ! Linked (owner,slot), or (0,declaration token) in one file.
        integer :: owner=0, slot=0, direct=0, reachable=0, selected=0
    end type
    type forwarding
        integer :: from,to,callee
        logical :: selected
    end type
    type procedure_summary
        integer :: opening=0, owner=0, direct=0, reachable=0, gaps=0
        integer, allocatable :: callees(:)
        type(dummy_effects), allocatable :: arguments(:)
        type(storage_effects), allocatable :: storage(:)
        integer :: nstorage=0
        integer, allocatable, private :: buckets(:)
        type(forwarding), allocatable, private :: links(:)
        integer, private :: nlinks=0
    end type
    type call_edge
        integer :: caller,callee
    end type
    type arm_change
        integer :: statement,token
    end type
    type transfer
        integer :: statement,unit,id
    end type
    type transfer_cursor
        integer :: count=0
        integer, allocatable :: candidates(:)
        integer, private :: last=0,n=0
        type(transfer), allocatable, private :: pending(:)
    contains
        procedure :: advance=>advance_transfer
        procedure :: reset=>reset_transfer
    end type
    type flow_cursor
        ! previous(:count) parallels the supplied result's events.
        integer, allocatable :: previous(:)
        integer, private :: last=0, barrier=0
        logical, private :: unsafe=.false.
        integer, allocatable, private :: writer(:), association(:), established(:)
        type(subscript_range), allocatable, private :: extent(:)
        type(arm_change), allocatable, private :: changes(:)
        integer, private :: nchanges=0
    contains
        procedure :: advance
        procedure :: reset
    end type
contains
    subroutine reset_transfer(self)
        class(transfer_cursor), intent(inout) :: self
        self%count=0
        self%last=0
        self%n=0
    end subroutine

    ! Possible matches on a straight-line successful path. A changed
    ! ID loses its name but remains eligible for a unit-wide WAIT.
    subroutine advance_transfer(self,idx,r)
        class(transfer_cursor), intent(inout) :: self
        type(semantic_index), intent(in) :: idx
        type(statement_effects), intent(in) :: r
        type(transfer), allocatable :: more(:)
        integer :: i,j,k,s,current,shift,kind,t
        logical :: waiting
        s=r%statement
        call idx%translate(s,current,shift)
        if (self%last+1/=current) call self%reset()
        self%last=current
        self%count=0
        kind=idx%items(s)%kind
        if (r%ncontrols/=0.or.idx%scopes(current)%code/=idx%context%stmt(current)+1) goto 100
        if (iand(r%gaps,not(gap_io))/=0) goto 100
        if (r%count==0) goto 100
        select case(kind)
        case(stmt_read,stmt_write,stmt_wait)
            if (r%unit_number<0) goto 100
        case(stmt_assignment)
        case default
            goto 100
        end select
        waiting=any(r%events(:r%count)%operation==effect_wait)
        if (waiting.and.self%n>0) then
            if (r%transfer_id<0) goto 100
            if (allocated(self%candidates)) then
                if (size(self%candidates)<self%n) deallocate(self%candidates)
            end if
            if (.not.allocated(self%candidates)) allocate(self%candidates(max(8,self%n)))
            k=0
            do i=1,self%n
                associate(p=>self%pending(i))
                    if (p%unit==r%unit_number.and.(r%transfer_id==0.or.r%transfer_id==p%id)) then
                        self%count=self%count+1
                        self%candidates(self%count)=p%statement
                    else
                        k=k+1
                        if (k/=i) self%pending(k)=p
                    end if
                end associate
            end do
            self%n=k
        end if
        do i=1,r%count
            associate(e=>r%events(i))
                if (e%operation==effect_invoke) goto 100
                if (e%operation/=effect_define.and.e%operation/=effect_undefine) cycle
                if (e%subject==0) goto 100
                t=r%subjects(e%subject)%root%declaration_token
                do j=1,self%n
                    if (self%pending(j)%id==t) self%pending(j)%id=0
                end do
            end associate
        end do
        if (.not.any(r%events(:r%count)%operation==effect_pending)) return
        if (.not.allocated(self%pending)) allocate(self%pending(8))
        if (self%n==size(self%pending)) then
            allocate(more(2*self%n))
            more(:self%n)=self%pending
            call move_alloc(more,self%pending)
        end if
        self%n=self%n+1
        self%pending(self%n)=transfer(s,r%unit_number,r%transfer_id)
        return
100     call self%reset()
    end subroutine

    ! Keep positions stable across growth: forwarding links use a
    ! negative position for a module object, positive for a dummy.
    integer function storage_index(summary,owner,slot) result(d)
        type(procedure_summary), intent(inout) :: summary
        integer, intent(in) :: owner,slot
        type(storage_effects), allocatable :: more(:)
        integer :: i,j
        if (.not.allocated(summary%storage)) then
            allocate(summary%storage(4))
            allocate(summary%buckets(8),source=0)
        end if
        j=locate(owner,slot)
        d=summary%buckets(j)
        if (d/=0) return
        if (summary%nstorage==size(summary%storage)) then
            allocate(more(2*summary%nstorage))
            more(:summary%nstorage)=summary%storage
            call move_alloc(more,summary%storage)
            deallocate(summary%buckets)
            allocate(summary%buckets(2*size(summary%storage)),source=0)
            do i=1,summary%nstorage
                j=locate(summary%storage(i)%owner,summary%storage(i)%slot)
                summary%buckets(j)=i
            end do
            j=locate(owner,slot)
        end if
        d=summary%nstorage+1
        summary%nstorage=d
        summary%buckets(j)=d
        summary%storage(d)=storage_effects(owner,slot)
    contains
        integer function locate(a,b) result(p)
            integer, intent(in) :: a,b
            integer :: k,n
            n=size(summary%buckets)
            p=1+iand(ieor(ishftc(a,5),ieor(a,b)),n-1)
            do
                k=summary%buckets(p)
                if (k==0) return
                if (summary%storage(k)%owner==a.and.summary%storage(k)%slot==b) return
                p=1+iand(p,n-1)
            end do
        end function
    end function

    ! Compare two designators in one statement, before application of
    ! masks. Distinct names alone do not disprove storage association.
    integer function overlap(idx,r,left,right) result(answer)
        type(semantic_index), intent(in) :: idx
        type(statement_effects), intent(in) :: r
        integer, intent(in) :: left,right
        answer=compare_paths(idx,r,left,r,right,huge(0))
    end function

    ! Compare two accesses assuming both occur in the same iteration
    ! of opening. This says nothing about execution order or reachability.
    integer function iteration_overlap(idx,r,left,s,right,opening) result(answer)
        type(semantic_index), intent(in) :: idx
        type(statement_effects), intent(in) :: r,s
        integer, intent(in) :: left,right,opening
        answer=iteration_relation(idx,r,left,s,right,opening,opening)
    end function

    ! Vary the selected loop, holding enclosing iterations fixed. The
    ! resulting distance is a necessary condition, not an execution proof.
    function iteration_distance(idx,r,left,s,right,opening,outermost) result(info)
        type(semantic_index), intent(in) :: idx
        type(statement_effects), intent(in) :: r,s
        integer, intent(in) :: left,right,opening
        integer, optional, intent(in) :: outermost
        type(distance_info) :: info
        integer :: relation,first
        first=opening
        if (present(outermost)) first=outermost
        relation=iteration_relation(idx,r,left,s,right,opening,first,info)
        if (relation==overlap_disjoint) info%status=distance_disjoint
        if (info%status==distance_disjoint) return
        if (relation/=overlap_shared.or..not.allocated(info%axes)) return
        call solve_distances(info)
    end function

    integer function iteration_relation(idx,r,left,s,right,opening,first,distances) result(answer)
        type(semantic_index), intent(in) :: idx
        type(statement_effects), intent(in) :: r,s
        integer, intent(in) :: left,right,opening
        type(distance_info), optional, intent(out) :: distances
        integer, intent(in) :: first
        answer=overlap_unknown
        if (.not.associated(idx%scopes)) return
        if (opening<1.or.opening>ubound(idx%scopes,1)) return
        if (idx%scopes(opening)%kind/=stmt_do.or.idx%scopes(opening)%closing<=opening) return
        if (.not.inside(r,left)) return
        if (.not.inside(s,right)) return
        if (present(distances)) then
            call read_axes(idx%context,idx%scopes,opening,first,distances)
            if (.not.allocated(distances%axes)) return
            if (any(distances%axes%step==0)) return
            if (any(distances%axes%trips==0)) then
                answer=overlap_disjoint
                return
            end if
        end if
        answer=compare_paths(idx,r,left,s,right,opening,distances)
    contains
        logical function inside(e,k)
            type(statement_effects), intent(in) :: e
            integer, intent(in) :: k
            integer :: j,current,shift
            inside=.false.
            if (.not.e%snapshot%matches(idx%context%snapshot)) return
            if (k<1.or.k>e%nsubjects) return
            associate(obj=>e%subjects(k))
                ! An alias can freeze a selector at a different time.
                if (obj%alias/=0) return
                if (obj%construct>opening.and.obj%locality/=locality_shared) return
                if (present(distances)) then
                    if (obj%construct>=first.and.obj%locality/=locality_shared) return
                end if
                do j=1,e%ncontrols
                    if (e%controls(j)%opening/=opening) cycle
                    inside=any(e%controls(j)%kind==[loop_iteration,concurrent_iteration])
                    return
                end do
                ! A concurrent mask belongs to its header's iteration;
                ! the loop bounds on the same statement do not.
                if (obj%role/=role_mask) return
                call idx%translate(e%statement,current,shift)
                inside=current==opening
            end associate
        end function
    end function

    integer function compare_paths(idx,r,left,s,right,fixed_through,distances) result(answer)
        type(semantic_index), intent(in) :: idx
        type(statement_effects), intent(in) :: r,s
        integer, intent(in) :: left,right,fixed_through
        type(distance_info), optional, intent(inout) :: distances
        integer :: i,j,k,relation
        logical :: uncertain
        answer=overlap_unknown
        if (left<1.or.left>r%nsubjects.or.right<1.or.right>s%nsubjects) return
        associate(a=>r%subjects(left),b=>s%subjects(right))
            ! SHARED retains the outer storage, including when the mask
            ! references it before the body locality bindings apply.
            if (.not.any(a%locality==[0,locality_shared]).or..not.any(b%locality==[0,locality_shared])) then
                if (a%construct/=b%construct.or.a%local_token/=b%local_token) return
            end if
            if (a%indirect.or.b%indirect.or.a%image/=0.or.b%image/=0) return
            if (a%storage_sequence/=0.and.a%storage_sequence==b%storage_sequence) then
                if (min(a%storage_offset,b%storage_offset)>=0) then
                    answer=overlap_disjoint
                    if (max(a%storage_offset,b%storage_offset)< &
                        min(a%storage_offset+a%storage_units,b%storage_offset+b%storage_units)) answer=overlap_shared
                    return
                end if
            end if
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
                if (s%selections(k)%bounds%empty()) then
                    answer=overlap_disjoint
                    return
                end if
            end do
            uncertain=.false.
            i=a%first
            j=b%first
            do while(i<=a%last.and.j<=b%last)
                associate(x=>r%selections(i),y=>s%selections(j))
                    if (x%kind==select_component.or.y%kind==select_component) then
                        if (x%kind/=y%kind) return
                        associate(v=>idx%context)
                            if (.not.same_name(v%text,v%lo,v%hi,v%hash,x%tokens%first,y%tokens%first)) then
                                answer=overlap_disjoint
                                return
                            end if
                        end associate
                    else
                        relation=compare_dimension(x,y,fixed_through,distances)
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
                if (s%selections(k)%bounds%stride==0) return
            end do
            ! Two whole arrays can both be empty. An explicit nonempty
            ! selection or a scalar provides a witness.
            if (a%rank/=0.and.b%rank/=0.and.a%last<a%first.and.b%last<b%first) return
            answer=overlap_shared
        end associate
    end function

    integer function compare_dimension(x,y,opening,distances) result(relation)
        type(effect_selection), intent(in) :: x,y
        integer, intent(in) :: opening
        type(distance_info), optional, intent(inout) :: distances
        relation=overlap_unknown
        if (x%index_token/=y%index_token.or.x%loop_opening/=y%loop_opening) return
        if (x%index_token==0) then
            if (x%origin==y%origin) relation=intersection(x%bounds,y%bounds)
            return
        end if
        ! Loops inside the selected nest can vary independently. Outside
        ! it, enclosing iterations are fixed. Within it, solve for a shift.
        if (x%loop_opening>opening) return
        if (present(distances)) then
            if (x%loop_opening>=distances%axes(1)%opening) then
                call constrain(distances,x%index_token,x%offset-y%offset)
                relation=merge(overlap_disjoint,overlap_shared,distances%status==distance_disjoint)
                return
            end if
        end if
        relation=merge(overlap_shared,overlap_disjoint,x%offset==y%offset)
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
                if (.not.associated(idx%lookup)) then
                    select case(idx%scopes(idx%scopes(s)%scope)%kind)
                    case(stmt_module,stmt_submodule)
                        do i=1,size(idx%scopes(s)%decl%entities)
                            t=idx%scopes(s)%decl%entities(i)%tokens%first
                            if (t>0) slots(t)=-1
                        end do
                    end select
                end if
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

    subroutine project_arguments(idx,r,summary,slots,unit)
        type(semantic_index), intent(in) :: idx
        type(statement_effects), intent(in) :: r
        type(procedure_summary), intent(inout) :: summary
        integer, intent(in) :: slots(0:),unit(0:)
        integer :: i,t,d,v
        type(forwarding), allocatable :: more(:)
        do i=1,r%count
            associate(e=>r%events(i))
                if (e%subject==0) cycle
                if (e%phase==phase_initial) cycle
                ! Intent grants permission. Only propagate effects observed
                ! in a body or imposed by argument evaluation and entry.
                if (e%evidence==evidence_interface.and.e%phase==phase_body) cycle
                associate(o=>r%subjects(e%subject))
                    if (o%locality/=0.and.o%locality/=locality_shared) cycle
                    t=o%root%declaration_token
                    d=position(e%subject)
                    if (d<0) then
                        associate(item=>summary%storage(-d))
                            item%direct=ibset(item%direct,e%operation)
                            item%reachable=item%direct
                            if (o%selected.or.e%masked) item%selected=ibset(item%selected,e%operation)
                        end associate
                        cycle
                    end if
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
                d=position(i)
                if (d==0.or.d>size(summary%arguments)) cycle
                if (d>0) then
                    if (summary%arguments(d)%declaration/=t) cycle
                end if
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
    contains
        integer function position(subject) result(pos)
            integer, intent(in) :: subject
            pos=0
            associate(o=>r%subjects(subject),b=>r%subjects(subject)%root)
                if (iand(b%attributes,is_constant)/=0) return
                pos=slots(b%declaration_token)
                if (pos>0) return
                if (associated(idx%lookup)) then
                    if (b%object_slot==0) return
                    if (.not.idx%lookup%module_scope(b%object_owner)) return
                else if (pos==0) then
                    return
                end if
                pos=0
                if (o%indirect.or.o%image/=0) then
                    summary%gaps=ior(summary%gaps,gap_alias)
                    return
                end if
                pos=-storage_index(summary,b%object_owner,merge(b%object_slot,b%declaration_token,b%object_owner/=0))
            end associate
        end function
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
            if (any(idx%items(s)%kind==[stmt_function,stmt_subroutine])) i=current
            do while(i>0)
                if (idx%scopes(i)%kind/=stmt_block) exit
                i=idx%scopes(i)%scope
            end do
            u=unit(i)
            if (u==0) cycle
            select case(idx%items(s)%kind)
            case(stmt_contains,stmt_empty)
                cycle
            end select
            call idx%statement_effects(s,r,work)
            units(u)%gaps=ior(units(u)%gaps,r%gaps)
            call project_arguments(idx,r,units(u),slots,unit)
            do j=1,r%count
                associate(e=>r%events(j))
                    if (e%phase==phase_initial) cycle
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
        integer :: i,u,v,old,missing,ops,parts,j,d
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
                if (u==v) cycle
                do j=1,units(v)%nstorage
                    associate(item=>units(v)%storage(j))
                        if (item%reachable==0) cycle
                        d=storage_index(units(u),item%owner,item%slot)
                        call combine(units(u)%storage(d),item%reachable,item%selected)
                    end associate
                end do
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
                        if (link%from<0) then
                            call combine(units(u)%storage(-link%from),ops,parts)
                            cycle
                        end if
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
    contains
        subroutine combine(item,mask,subset)
            type(storage_effects), intent(inout) :: item
            integer, intent(in) :: mask,subset
            if (iand(mask,not(item%reachable))/=0.or.iand(subset,not(item%selected))/=0) changed=.true.
            item%reachable=ior(item%reachable,mask)
            item%selected=ior(item%selected,subset)
        end subroutine
    end subroutine

    subroutine reset(self)
        class(flow_cursor), intent(inout) :: self
        if (allocated(self%writer)) deallocate(self%writer,self%association,self%established,self%extent)
        self%last=0
        self%nchanges=0
        self%barrier=0
        self%unsafe=.false.
    end subroutine

    subroutine advance(self,idx,r)
        class(flow_cursor), intent(inout) :: self
        type(semantic_index), intent(in) :: idx
        type(statement_effects), intent(in) :: r
        integer :: s,current,shift,i,t,dest,ptr,target,n,parent,kind
        type(subscript_range) :: part
        type(arm_change), allocatable :: more(:)
        logical :: guarded,boundary
        s=r%statement
        call idx%translate(s,current,shift)
        if (current/=self%last+1) call self%reset()
        self%last=current
        if (allocated(self%previous)) then
            if (size(self%previous)<r%count) deallocate(self%previous)
        end if
        if (.not.allocated(self%previous)) allocate(self%previous(max(8,r%count*2)))
        self%previous(:r%count)=0
        kind=idx%items(s)%kind
        guarded=kind==stmt_if_stmt.and.idx%items(s)%action_kind==stmt_assignment
        parent=idx%scopes(current)%parent
        boundary=kind==stmt_if
        if (kind==stmt_branch.or.kind==stmt_end_construct) then
            if (parent==0) goto 100
            if (idx%scopes(parent)%kind/=stmt_if) goto 100
            boundary=.true.
            ! An arm's assignments do not dominate the next arm or
            ! the join. Kill only changed facts. An earlier arm may
            ! already have killed a fact, in which case it stays unknown.
            do while(self%nchanges>0)
                associate(change=>self%changes(self%nchanges))
                    if (change%statement<=parent) exit
                    t=change%token
                    if (t>0) self%writer(t)=0
                    if (t<0) self%established(-t)=0
                end associate
                self%nchanges=self%nchanges-1
            end do
        end if
        if ((kind/=stmt_assignment.and..not.guarded.and..not.boundary).or.iand(r%gaps,not(gap_alias))/=0.or. &
            idx%scopes(current)%code/=idx%context%stmt(current)+1) goto 100
        do i=1,r%ncontrols
            if (r%controls(i)%kind/=condition_true.and.r%controls(i)%kind/=condition_false) goto 100
        end do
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
                if (boundary.and.e%operation/=effect_read) goto 100
                associate(o=>r%subjects(e%subject))
                    t=o%root%declaration_token
                    if (o%image/=0.or.t==0.or.o%root%object_slot/=0) goto 100
                    if (iand(o%root%attributes,is_dummy)/=0) goto 100
                    part=subscript_range()
                    if (o%selected) then
                        if (o%last/=o%first.or.o%indirect) goto 100
                        associate(step=>r%selections(o%first))
                            if (step%kind/=select_index.and.step%kind/=select_range) goto 100
                            if (step%origin/=0) goto 100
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
        if (boundary) return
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
        if (.not.guarded.and.r%ncontrols>0) then
            if (.not.allocated(self%changes)) allocate(self%changes(16))
            if (self%nchanges==size(self%changes)) then
                allocate(more(2*self%nchanges))
                more(:self%nchanges)=self%changes
                call move_alloc(more,self%changes)
            end if
            self%nchanges=self%nchanges+1
            self%changes(self%nchanges)=arm_change(current,merge(-ptr,dest,ptr/=0))
        end if
        return
100     self%previous(:r%count)=0
        self%nchanges=0
        self%barrier=s
    end subroutine
end module
