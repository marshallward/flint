! Attribute candidate dependencies to reachable structured DO headers.
module loop_dependencies
    use control_flow, only: flow_graph, flow_successors
    use declarations, only: same_name
    use loop_distances, only: distance_info, read_axes
    use flint_semantics, only: semantic_index
    use flint_statements, only: stmt_do, stmt_goto, stmt_exit, stmt_return, stmt_stop, stmt_error_stop, &
        stmt_arithmetic_if, stmt_fail_image, stmt_cycle, stmt_assignment
    use data_dependencies, only: data_graph, data_edge, analyze_data_dependencies, indexed_access
    use reaching_definitions, only: reaching_info
    implicit none
    private
    public :: loop_summary, loop_issue, analyze_loop_dependencies, analyze_dependencies

    type loop_issue
        integer :: action
        character(24) :: reason
        integer :: token=0
        character(24) :: cause=''
    end type
    type loop_summary
        integer :: header=0
        character(16) :: status='none-detected'
        integer, allocatable :: carried(:)
        type(loop_issue), allocatable :: issues(:),warnings(:)
    end type
contains
    ! One selected view, one stream of statement effects. The graph
    ! owns the edges referenced by the optional loop summaries.
    subroutine analyze_dependencies(idx,g,deps,loops,file_id,accesses)
        type(semantic_index), intent(inout) :: idx
        type(flow_graph), intent(in) :: g
        type(data_graph), intent(out) :: deps
        type(loop_summary), allocatable, optional, intent(out) :: loops(:)
        integer, optional, intent(in) :: file_id
        type(indexed_access), allocatable, optional, intent(out) :: accesses(:)
        type(reaching_info) :: info
        type(flow_successors) :: forward
        call analyze_data_dependencies(idx,g,info,deps,file_id,forward,accesses)
        if (.not.present(loops).or..not.deps%loop_ready) return
        call summarize_loops(idx,g,info,deps,forward,loops)
    end subroutine

    subroutine analyze_loop_dependencies(idx,g,info,deps,loops)
        type(semantic_index), intent(in) :: idx
        type(flow_graph), intent(in) :: g
        type(reaching_info), intent(in) :: info
        type(data_graph), intent(in) :: deps
        type(loop_summary), allocatable, intent(out) :: loops(:)
        type(flow_successors) :: forward

        if (.not.allocated(deps%nodes).or..not.allocated(info%writes)) return
        if (.not.deps%loop_ready.or.allocated(g%problem)) return
        if (.not.g%origin%snapshot%matches(idx%context%snapshot)) return
        if (.not.info%origin%matches(g%origin).or..not.deps%origin%matches(g%origin)) return
        call forward%build(g)
        call summarize_loops(idx,g,info,deps,forward,loops)
    end subroutine

    subroutine summarize_loops(idx,g,info,deps,forward,loops)
        type(semantic_index), intent(in) :: idx
        type(flow_graph), intent(in) :: g
        type(reaching_info), intent(in) :: info
        type(data_graph), intent(in) :: deps
        type(flow_successors), intent(in) :: forward
        type(loop_summary), allocatable, intent(out) :: loops(:)
        integer, allocatable :: writer(:),node(:),queue(:),edges(:),trips(:),invariant(:),reset(:)
        type(loop_issue), allocatable :: issues(:),warnings(:)
        logical, allocatable :: seen(:),conflict(:),local(:)
        integer :: m,a,i,h,n,opening,closing,ne,ni,nw
        type(distance_info), allocatable :: controls(:)
        logical :: repeats,local_writes
        m=size(g%actions)
        allocate(writer(m),node(m),source=0)
        allocate(trips(m),source=-1)
        nw=3*m
        do i=1,size(deps%nodes)
            if (allocated(deps%nodes(i)%array_issues)) nw=nw+size(deps%nodes(i)%array_issues)
        end do
        allocate(warnings(nw))
        allocate(invariant(m),reset(m),source=0)
        allocate(local(m),source=.false.)
        allocate(queue(m),seen(m),conflict(m),edges(size(deps%edges)),issues(m+1))
        do i=1,size(info%writes)
            writer(info%writes(i)%action)=info%writes(i)%declaration
            reset(info%writes(i)%action)=info%writes(i)%reset_opening
            local(info%writes(i)%action)=info%writes(i)%independent_local
        end do
        ! Intersect the enclosing loops proved safe for every uncertain read.
        do i=1,size(info%reads)
            associate(r=>info%reads(i))
                if (.not.r%unknown) cycle
                a=r%action
                invariant(a)=max(invariant(a),r%invariant_opening)
                if (r%invariant_opening==0) invariant(a)=huge(0)
            end associate
        end do
        do i=1,size(deps%nodes)
            node(deps%nodes(i)%action)=i
        end do
        allocate(loops(count(forward%owner/=0.and.g%actions%kind==stmt_do)))
        allocate(controls(size(loops)))
        n=0
        do h=2,m
            if (forward%owner(h)==0.or.g%actions(h)%kind/=stmt_do) cycle
            n=n+1
            loops(n)%header=h
            opening=g%actions(h)%statement
            call read_axes(idx%context,idx%items,opening,opening,controls(n))
            if (.not.allocated(controls(n)%axes)) cycle
            if (size(controls(n)%axes)==1) trips(h)=controls(n)%axes(1)%trips
        end do
        do n=1,size(loops)
            h=loops(n)%header
            ne=0
            ni=0
            nw=0
            conflict=.false.
            opening=g%actions(h)%statement
            closing=idx%items(opening)%closing
            repeats=.true.
            if (.not.allocated(controls(n)%axes).or.closing<=opening) then
                call flag(h,'unsupported-loop')
            else
                if (any(controls(n)%axes%step==0)) call flag(h,'unknown-step')
                if (any(controls(n)%axes%trips==0).or.all(controls(n)%axes%trips==1)) repeats=.false.
            end if
            ! A write after the read, even on another branch, can make
            ! pointer association relevant to the enclosing loop.
            local_writes=closing>opening.and.allocated(info%local_writes)
            if (local_writes) then
                do a=h,m
                    if (g%actions(a)%statement>closing) exit
                    if (info%local_writes(a)) cycle
                    local_writes=.false.
                    exit
                end do
            end if
            do a=h,m
                if (a>h.and.g%actions(a)%statement>closing) exit
                if (forward%owner(a)==0) cycle
                call check_action(a)
            end do
            do i=1,size(deps%edges)
                if (.not.repeats) exit
                if (.not.carried(deps%edges(i))) cycle
                ne=ne+1
                edges(ne)=i
            end do
            if (ne>0.and.all(issues(:ni)%reason=='scalar-unknown')) call private_temporaries()
            associate(loop=>loops(n))
                loop%carried=edges(:ne)
                loop%issues=issues(:ni)
                loop%warnings=warnings(:nw)
                if (ni>0) loop%status='unknown'
                if (ne>0) loop%status='carried'
            end associate
        end do
    contains
        ! Keep WAR/WAW edges: the storage is still shared until the user
        ! makes a private copy. Only suggest an unconditional local reset
        ! with no carried input or later use of the final value.
        subroutine private_temporaries()
            integer :: j,k,t,first,child,p,finish,start
            logical :: candidate
            if (controls(n)%concurrent.or.closing<=opening) return
            finish=g%origin%closing
            if (finish<=closing.or.finish>ubound(idx%items,1)) return
            ! A use before this loop can observe its final value on
            ! the next trip around an enclosing loop.
            start=opening
            p=idx%items(opening)%parent
            do while(p>=max(1,g%origin%first))
                if (idx%items(p)%kind==stmt_do) start=p
                if (idx%items(p)%parent>=p) return
                p=idx%items(p)%parent
            end do
            do j=1,ne
                associate(e=>deps%edges(edges(j)))
                    if (allocated(e%axes).or.e%kind/='WAW') cycle
                    k=e%target
                    if (.not.local(k).or.conflict(k)) cycle
                    conflict(k)=.true.
                    associate(others=>deps%edges(edges(:ne)))
                        if (any(others%kind=='RAW'.and.others%declaration==e%declaration)) cycle
                    end associate
                    child=g%actions(k)%statement
                    if (idx%items(child)%kind/=stmt_assignment) cycle
                    p=idx%items(child)%parent
                    do while(p>opening)
                        if (idx%items(p)%kind/=stmt_do) exit
                        child=p
                        p=idx%items(child)%parent
                        if (p<opening) exit
                        if (child/=p+1.or.idx%items(child)%closing/=idx%items(p)%closing-1) then
                            p=0
                            exit
                        end if
                    end do
                    if (p/=opening) cycle
                    first=e%write_token
                    if (first==0) cycle
                    candidate=.true.
                    associate(v=>idx%context)
                        do t=v%stmt(start)+1,g%actions(k)%last
                            if (t==first) cycle
                            if (same_name(v%text,v%lo,v%hi,v%hash,first,t)) candidate=.false.
                        end do
                        if (.not.candidate) cycle
                        do t=v%stmt(closing+1)+1,v%stmt(finish)
                            if (same_name(v%text,v%lo,v%hi,v%hash,first,t)) then
                                candidate=.false.
                                exit
                            end if
                        end do
                    end associate
                    if (.not.candidate) cycle
                    nw=nw+1
                    warnings(nw)=loop_issue(k,'private-temporary',first)
                end associate
            end do
        end subroutine

        subroutine flag(action,reason)
            integer, intent(in) :: action
            character(*), intent(in) :: reason
            type(loop_issue), allocatable :: more(:)
            if (ni==size(issues)) then
                allocate(more(2*ni))
                more(:ni)=issues
                call move_alloc(more,issues)
            end if
            ni=ni+1
            issues(ni)=loop_issue(action,reason)
        end subroutine

        subroutine check_action(k)
            integer, intent(in) :: k
            integer :: j
            logical :: isolated_store
            select case(g%actions(k)%kind)
            case(stmt_goto,stmt_arithmetic_if,stmt_exit,stmt_return,stmt_stop,stmt_error_stop,stmt_fail_image,stmt_cycle)
                call flag(k,'control-transfer')
            end select
            if (node(k)==0) return
            isolated_store=.false.
            if (allocated(info%stores)) isolated_store=info%stores(k)%opening>0.and.info%stores(k)%opening<=opening
            associate(item=>deps%nodes(node(k)))
                if (item%ieee_gap) then
                    nw=nw+1
                    warnings(nw)=loop_issue(k,'ieee-environment')
                end if
                if (allocated(item%array_issues)) then
                    do j=1,size(item%array_issues)
                        associate(detail=>item%array_issues(j))
                            if (opening<detail%first.or.opening>detail%last) cycle
                            if (isolated_store.and.detail%cause=='array-pointer') then
                                nw=nw+1
                                warnings(nw)=loop_issue(k,'pointer-destination',detail%token,detail%cause)
                                cycle
                            end if
                            if (local_writes.and.(detail%cause=='array-pointer'.or.detail%cause=='array-target')) then
                                nw=nw+1
                                warnings(nw)=loop_issue(k,'read-only-alias',detail%token,detail%cause)
                                cycle
                            end if
                            if (detail%cause=='unordered-conflict') then
                                call flag(k,'unordered-conflict')
                            else
                                call flag(k,'array-unknown')
                                issues(ni)%cause=detail%cause
                            end if
                            issues(ni)%token=detail%token
                        end associate
                    end do
                end if
                ! A tracked element write limits scalar reaching definitions
                ! but is already considered by the array dependence pass.
                if (item%barrier.and..not.item%element_write.and..not.(item%alias_gap.and.(local_writes.or.isolated_store))) then
                    if (item%alias_gap) then
                        call flag(k,'alias-unknown')
                    else
                        call flag(k,'incomplete-effects')
                    end if
                end if
                ! Incoming bounds are evaluated before this loop starts.
                if (k/=h.and.(item%unknown.or.item%order_unknown)) then
                    if ((item%unknown.and.(invariant(k)==0.or.invariant(k)>opening)).or. &
                        (item%order_unknown.and.(reset(k)==0.or.reset(k)>opening))) then
                        call flag(k,'scalar-unknown')
                    else if (item%unknown) then
                        nw=nw+1
                        warnings(nw)=loop_issue(k,'incoming-scalar')
                    end if
                end if
            end associate
        end subroutine

        logical function carried(e) result(found)
            type(data_edge), intent(in) :: e
            integer :: j
            found=.false.
            if (e%source<=h.or.e%target<=h) return
            if (max(g%actions(e%source)%statement,g%actions(e%target)%statement)>closing) return
            if (allocated(e%axes)) then
                ! Only the first differing coordinate carries the edge.
                do j=1,size(e%axes)
                    if (e%axes(j)%distance==0) cycle
                    found=e%axes(j)%opening==opening
                    return
                end do
                return
            end if
            ! The induction variable is maintained by the loop itself.
            if (e%kind/='WAR'.and.g%actions(e%source)%kind==stmt_do) return
            if (e%kind/='RAW'.and.g%actions(e%target)%kind==stmt_do) return
            if (e%kind=='WAR'.and.writer(e%source)==e%declaration) return
            if (.not.route(e%source,h,e%declaration)) return
            if (.not.route(h,e%target,e%declaration)) return
            if (controls(n)%concurrent) then
                ! A sequential CFG traversal cannot order concurrent
                ! iterations. Report the shared scalar at its write.
                j=merge(e%source,e%target,e%kind=='RAW')
                if (.not.conflict(j)) call flag(j,'unordered-conflict')
                conflict(j)=.true.
                return
            end if
            found=.true.
        end function

        ! Scalar graph edges do not encode which loop back edge was
        ! traversed. Require a path on each side of this header without
        ! another definition, staying inside this particular loop.
        logical function route(start,finish,decl) result(found)
            integer, intent(in) :: start,finish,decl
            integer :: front,tail,current,block,edge,next,via
            seen=.false.
            seen(start)=.true.
            front=1
            tail=1
            queue(1)=start
            found=.true.
            do while(front<=tail)
                current=queue(front)
                front=front+1
                block=forward%owner(current)
                edge=forward%first(block)
                if (current<g%blocks(block)%last) edge=-1
                do while(edge/=0)
                    if (edge<0) then
                        next=current+1
                        edge=0
                    else
                        via=edge
                        edge=forward%next(edge)
                        if (trips(current)==0.and.g%edges(via)%kind=='body') cycle
                        next=g%blocks(g%edges(via)%target)%first
                    end if
                    ! On first entry a known nonempty inner loop must
                    ! execute its body. Only a latch can take the done
                    ! edge. Do not mark the header visited on entry.
                    do while(next>current.and.next/=finish)
                        if (trips(next)<=0.or.writer(next)==decl) exit
                        if (g%actions(next)%statement>closing.or.next==m) exit
                        next=next+1
                    end do
                    if (next==finish) return
                    if (next<=h) cycle
                    if (seen(next).or.writer(next)==decl.or.g%actions(next)%statement>closing) cycle
                    seen(next)=.true.
                    tail=tail+1
                    queue(tail)=next
                end do
            end do
            found=.false.
        end function
    end subroutine
end module loop_dependencies
