! Direct element accesses in structured loop nests. Distance constrains
! the iterations; CFG paths constrain the ordering within an iteration.
submodule (data_dependencies) array_dependencies
    use control_flow, only: reachable
    use loop_distances, only: solve_distances
    use reaching_definitions, only: analyze_reaching, action_visitor
    use flint_semantics, only: statement_effects, effect_workspace
    use flint_effects, only: effect_read, effect_define, evidence_direct, select_index, select_component, &
        select_unknown, loop_iteration, concurrent_iteration, locality_shared
    use flint_effects, only: effect_event, effect_subject, evidence_intrinsic, evidence_interface, gap_alias
    use flint_flow, only: iteration_distance, distance_info, distance_candidate, distance_disjoint, &
        iteration_overlap, overlap_shared, overlap_unknown
    use flint_statements, only: stmt_assignment, stmt_do, stmt_goto, stmt_if_stmt
    use flint_roles, only: role_mask
    use declared_types, only: is_pointer, is_target, is_constant
    implicit none
    type access_site
        integer :: action,subject,previous
        logical :: write
    end type
    type action_record
        type(statement_effects), allocatable :: effects
        integer, allocatable :: loops(:)
        integer :: writer=0
        integer :: first_input=0,invariant_opening=0
        logical :: gap=.false.
    end type
    type, extends(action_visitor) :: array_scan
        type(data_node), allocatable :: nodes(:)
        type(action_record), allocatable :: records(:)
        type(access_site), allocatable :: sites(:)
        integer, allocatable :: head(:),header(:)
        integer :: count=0
    contains
        procedure :: visit => collect_arrays
    end type
contains
    module procedure analyze_data_dependencies
        type(array_scan) :: scan
        type(flow_successors) :: local
        if (allocated(g%problem).or..not.g%origin%snapshot%matches(idx%context%snapshot)) return
        call initialize(scan,idx,g)
        call analyze_reaching(idx,g,info,file_id,include_writes=.true.,visitor=scan)
        if (.not.allocated(info%reads)) return
        if (present(accesses)) call collect_indices(scan,info,accesses)
        if (present(forward)) then
            call finish(scan,idx,g,info,graph,forward)
        else
            call finish(scan,idx,g,info,graph,local)
        end if
    end procedure

    subroutine collect_indices(scan,info,accesses)
        type(array_scan), intent(in) :: scan
        type(reaching_info), intent(in) :: info
        type(indexed_access), allocatable, intent(out) :: accesses(:)
        type(indexed_access), allocatable :: more(:)
        integer :: i,j,n
        n=0
        allocate(accesses(max(1,scan%count)))
        do i=1,scan%count
            associate(site=>scan%sites(i))
                associate(r=>scan%records(site%action)%effects)
                    associate(o=>r%subjects(site%subject))
                        if (any(r%selections(o%first:o%last)%kind/=select_index)) cycle
                        do j=o%first,o%last
                            if (r%selections(j)%index_token==0) cycle
                            call append(indexed_access(r%selections(j)%index_token,o%token,j-o%first+1,site%write))
                        end do
                    end associate
                end associate
            end associate
        end do
        do i=1,size(info%stores)
            associate(store=>info%stores(i))
                if (store%opening==0) cycle
                do j=1,size(store%indices)
                    call append(indexed_access(store%indices(j),store%token,j,.true.))
                end do
            end associate
        end do
        if (n<size(accesses)) accesses=accesses(:n)
    contains
        subroutine append(access)
            type(indexed_access), intent(in) :: access
            if (n==size(accesses)) then
                allocate(more(2*n))
                more(:n)=accesses
                call move_alloc(more,accesses)
            end if
            n=n+1
            accesses(n)=access
        end subroutine
    end subroutine

    ! Standalone graph construction already has scalar results.
    module procedure graph_with_arrays
        type(array_scan) :: scan
        type(flow_successors) :: forward
        type(statement_effects) :: r
        type(effect_workspace) :: work
        integer :: a,b,s,last
        call initialize(scan,idx,g)
        last=0
        do b=2,size(g%blocks)
            if (g%blocks(b)%reach/=reachable.or.g%blocks(b)%first==0) cycle
            do a=g%blocks(b)%first,g%blocks(b)%last
                s=g%actions(a)%statement
                if (s/=last) call idx%statement_effects(s,r,work,concurrent_controls=.true.)
                last=s
                call scan%visit(idx,g,a,r,file_id)
            end do
        end do
        call finish(scan,idx,g,info,graph,forward)
    end procedure

    subroutine initialize(scan,idx,g)
        type(array_scan), intent(out) :: scan
        type(semantic_index), intent(in) :: idx
        type(flow_graph), intent(in) :: g
        integer :: m
        m=size(g%actions)
        allocate(scan%nodes(m),scan%records(m),scan%sites(m))
        allocate(scan%head(size(idx%context%hash)),scan%header(size(idx%items)),source=0)
    end subroutine

    subroutine report(item,issue)
        type(data_node), intent(inout) :: item
        type(array_issue), intent(in) :: issue
        integer :: k
        item%array_unknown=.true.
        if (.not.allocated(item%array_issues)) allocate(item%array_issues(0))
        do k=1,size(item%array_issues)
            associate(old=>item%array_issues(k))
                if (old%token/=issue%token.or.old%cause/=issue%cause.or.old%first/=issue%first) cycle
                old%last=max(old%last,issue%last)
                return
            end associate
        end do
        item%array_issues=[item%array_issues,issue]
    end subroutine

    subroutine collect_arrays(self,idx,g,a,r,file_id)
        class(array_scan), intent(inout) :: self
        type(semantic_index), intent(in) :: idx
        type(flow_graph), intent(in) :: g
        integer, intent(in) :: a
        type(statement_effects), intent(in) :: r
        integer, optional, intent(in) :: file_id
        integer :: j,gaps
        logical :: condition
        associate(act=>g%actions(a),node=>self%nodes(a),rec=>self%records(a))
            if (act%kind==stmt_do) self%header(act%statement)=a
            do j=1,r%count
                call capture(a,j)
            end do
            condition=act%kind==stmt_if_stmt
            gaps=r%storage_gaps(condition)
            rec%gap=gaps/=0.or.node%array_unknown
            node%element_write=rec%writer/=0.and.gaps==0
            node%ieee_gap=merge(r%ieee_condition,r%ieee_action,condition)
            if (node%ieee_gap) node%action=a
            node%alias_gap=gaps==gap_alias
        end associate
    contains

        ! Classify the reference before retaining a copy of its effects.
        ! An intrinsic can read an element; only a direct assignment
        ! supplies a definite element write.
        function exclusion(o,ev,kind) result(cause)
            type(effect_subject), intent(in) :: o
            type(effect_event), intent(in) :: ev
            integer, intent(in) :: kind
            character(24) :: cause
            integer :: l
            logical :: write
            write=ev%operation==effect_define
            if (o%indirect.or.iand(o%root%attributes,is_pointer)/=0) then
                cause='array-pointer'
            else if (iand(o%root%attributes,is_target)/=0) then
                cause='array-target'
            else if (ev%evidence==evidence_interface) then
                cause='array-call-argument'
            else if (ev%evidence/=evidence_direct.and.(write.or.ev%evidence/=evidence_intrinsic)) then
                cause='array-effect'
            else if (o%alias/=0.or.o%storage_group/=0.or.o%image/=0.or. &
                     .not.any(o%locality==[0,locality_shared])) then
                cause='array-storage'
            else if (ev%possible.or.ev%masked.or.(write.and.kind/=stmt_assignment)) then
                cause='array-effect'
            else if (o%rank/=0) then
                cause='array-rank'
            else if (.not.idx%matches_declaration(o%root,file_id)) then
                cause='array-storage'
            else
                cause='array-subscript-unknown'
                do l=o%first,o%last
                    associate(part=>r%selections(l))
                        if (part%kind==select_component) cycle
                        if (part%kind==select_index.and.(part%index_token/=0.or.part%bounds%stride/=0)) cycle
                        return
                    end associate
                end do
                ! Bounds precede the iterations; a mask belongs to the body.
                cause=''
                if (kind==stmt_do.and.o%role/=role_mask) cause='array-bound'
            end if
        end function

        subroutine capture(action,event)
            integer, intent(in) :: action,event
            type(access_site), allocatable :: more(:)
            integer :: id,t,l,root
            character(24) :: cause
            logical :: write
            associate(ev=>r%events(event),act=>g%actions(action),rec=>self%records(action),node=>self%nodes(action))
                id=ev%subject
                if (id==0.or..not.any(ev%operation==[effect_read,effect_define])) return
                write=ev%operation==effect_define
                associate(o=>r%subjects(id))
                    t=o%token
                    if (t<act%first.or.t>act%last.or.iand(o%root%attributes,is_constant)/=0) return
                    if (o%rank<=0) then
                        if (o%first>o%last) return
                        if (.not.any(r%selections(o%first:o%last)%kind==select_index).and. &
                            .not.any(r%selections(o%first:o%last)%kind==select_unknown)) return
                    end if
                    node%action=action
                    node%array_access=.true.
                    root=o%root%declaration_token
                    cause=exclusion(o,ev,act%kind)
                    if (cause/='') then
                        call report(node,array_issue(t,cause))
                        return
                    end if
                    if (.not.allocated(rec%loops)) then
                        allocate(rec%loops(0))
                        do l=1,r%ncontrols
                            if (any(r%controls(l)%kind==[loop_iteration,concurrent_iteration])) &
                                rec%loops=[rec%loops,r%controls(l)%opening]
                        end do
                        if (act%kind==stmt_do) rec%loops=[rec%loops,act%statement]
                    end if
                    if (size(rec%loops)==0) then
                        call report(node,array_issue(t,'array-outside-loop'))
                        return
                    end if
                    if (.not.allocated(rec%effects)) then
                        allocate(rec%effects)
                        call r%copy_active(rec%effects)
                    end if
                    if (self%count==size(self%sites)) then
                        allocate(more(2*self%count))
                        more(:self%count)=self%sites
                        call move_alloc(more,self%sites)
                    end if
                    self%count=self%count+1
                    self%sites(self%count)=access_site(action,id,self%head(root),write)
                    self%head(root)=self%count
                    if (write) rec%writer=self%count
                end associate
            end associate
        end subroutine
    end subroutine

    subroutine finish(scan,idx,g,info,graph,forward)
        type(array_scan), intent(inout) :: scan
        type(semantic_index), intent(in) :: idx
        type(flow_graph), intent(in) :: g
        type(reaching_info), intent(in) :: info
        type(data_graph), intent(out) :: graph
        type(flow_successors), intent(out) :: forward
        integer :: j
        call forward%build(g)
        graph%origin=g%origin
        call scalar_edges(info,scan%nodes,graph%edges)
        ! The lower bound can use the first scalar input to a DO header.
        ! Require an exact token match before using its invariant scope.
        do j=1,size(info%reads)
            associate(r=>info%reads(j))
                if (g%actions(r%action)%kind/=stmt_do) cycle
                associate(rec=>scan%records(r%action))
                    if (rec%first_input/=0.and.rec%first_input<=r%token) cycle
                    rec%first_input=r%token
                    rec%invariant_opening=r%invariant_opening
                end associate
            end associate
        end do
        call array_edges(idx,g,forward,scan%nodes,scan%records,scan%sites(:scan%count),scan%header,graph%edges)
        graph%loop_ready=allocated(info%writes)
        graph%nodes=pack(scan%nodes,scan%nodes%action/=0)
    end subroutine

    subroutine array_edges(idx,g,forward,nodes,records,sites,header,edges)
        type(semantic_index), intent(in) :: idx
        type(flow_graph), intent(in) :: g
        type(flow_successors), intent(in) :: forward
        type(data_node), intent(inout) :: nodes(:)
        type(action_record), intent(in) :: records(:)
        type(access_site), intent(in) :: sites(:)
        integer, intent(in) :: header(:)
        type(data_edge), allocatable, intent(inout) :: edges(:)
        integer, allocatable :: queue(:)
        logical, allocatable :: seen(:)
        integer :: j,k,used
        allocate(queue(size(g%actions)),seen(size(g%actions)))
        used=size(edges)
        do j=1,size(sites)
            ! A single write may revisit the same element, e.g. a(i)
            ! inside an outer k loop. Check the write against itself.
            if (sites(j)%write) call compare(j,j)
            k=sites(j)%previous
            do while(k/=0)
                if (sites(j)%write.or.sites(k)%write) call compare(k,j)
                k=sites(k)%previous
            end do
        end do
        if (used<size(edges)) edges=edges(:used)
    contains
        subroutine compare(i,j)
            integer, intent(in) :: i,j
            type(distance_info) :: d
            integer :: x,y,inner,axis,from,to,carry,common
            logical :: uncertain,revisit
            x=sites(i)%action
            y=sites(j)%action
            associate(p=>records(x),q=>records(y))
                common=0
                do axis=1,min(size(p%loops),size(q%loops))
                    if (p%loops(axis)/=q%loops(axis)) exit
                    common=axis
                end do
                if (common/=max(size(p%loops),size(q%loops))) then
                    inner=0
                    if (common>0) inner=p%loops(common)
                    call unresolved(i,j,'array-different-nests',1,inner)
                    return
                end if
                inner=p%loops(size(p%loops))
                d=iteration_distance(idx,p%effects,sites(i)%subject,q%effects,sites(j)%subject,inner,p%loops(1))
            end associate
            revisit=.false.
            if (d%partial.and..not.d%concurrent) call refine_distance(d,x==y,revisit)
            if (d%status==distance_disjoint) return
            if (revisit) then
                if (any(d%axes%trips==0)) return
                if (any(.not.d%axes%constrained.and.d%axes%trips==1)) return
            else if (d%status/=distance_candidate) then
                if (d%partial) then
                    ! A matching subscript pins that index even if an
                    ! enclosing loop changes the inner starting value.
                    ! For a carried dependency the outer indices are fixed.
                    do axis=1,size(d%axes)
                        associate(dim=>d%axes(axis))
                            if (dim%constrained.and.dim%index_delta==0) cycle
                            call unresolved(i,j,'array-distance-unknown',dim%opening,dim%opening)
                        end associate
                    end do
                    return
                end if
                call unresolved(i,j,'array-distance-unknown',1,inner)
                return
            end if
            from=i
            to=j
            ! A same-statement read precedes its definition. The next
            ! execution reads the previous write, never the reverse.
            if (revisit.and..not.sites(i)%write) then
                from=j
                to=i
            end if
            carry=0
            do axis=1,size(d%axes)
                if (d%axes(axis)%distance==0) cycle
                ! No before/after ordering between concurrent iterations.
                if (d%axes(axis)%concurrent) then
                    call unresolved(i,j,'unordered-conflict',d%axes(axis)%opening,d%axes(axis)%opening)
                    return
                end if
                carry=d%axes(axis)%opening
                if (d%axes(axis)%distance<0) then
                    from=j
                    to=i
                    d%axes%distance=-d%axes%distance
                    d%axes%index_delta=-d%axes%index_delta
                end if
                exit
            end do
            uncertain=revisit.or.records(x)%gap.or.records(y)%gap
            if (carry==0) then
                if (x==y) return
                if (.not.path(x,y,inner,i,uncertain)) return
            else
                ! Require a route to a latch and from the next header to
                ! the consumer. Longer distances may span other writes.
                if (header(carry)==0) then
                    call unresolved(i,j,'array-path',1,inner)
                    return
                end if
                if (carry/=inner.or.d%axes(axis)%distance/=1) uncertain=.true.
                if (.not.path(sites(from)%action,header(carry),carry,from,uncertain)) return
                if (.not.path(header(carry),sites(to)%action,carry,to,uncertain)) return
            end if
            call append_edge(from,to,d,uncertain)
        end subroutine

        ! Once an outer coordinate changes, matching inner subscripts
        ! imply equal iteration numbers only with an unchanged start.
        subroutine refine_distance(d,same_action,revisit)
            type(distance_info), intent(inout) :: d
            logical, intent(in) :: same_action
            logical, intent(out) :: revisit
            integer :: k,first,h
            revisit=.false.
            select case(count(.not.d%axes%constrained))
            case(0)
                first=findloc(d%axes%index_delta/=0,.true.,dim=1)
                if (first==0) return
            case(1)
                if (.not.same_action.or.any(d%axes%index_delta/=0)) return
                first=findloc(d%axes%constrained,.false.,dim=1)
            case default
                return
            end select
            do k=first+1,size(d%axes)
                if (d%axes(k)%literal_start) cycle
                h=header(d%axes(k)%opening)
                if (h==0.or.d%axes(k)%start_token==0) return
                if (records(h)%first_input/=d%axes(k)%start_token) return
                if (records(h)%invariant_opening==0.or.records(h)%invariant_opening>d%axes(first)%opening) return
                d%axes(k)%invariant_start=.true.
            end do
            if (d%axes(first)%constrained) then
                call solve_distances(d)
            else
                ! An omitted index permits many distances. Pick adjacent
                ! iterations as a candidate, not a unique solution.
                d%axes(first)%distance=1
                d%axes(first)%index_delta=d%axes(first)%step
                d%axes%known=.true.
                revisit=.true.
            end if
        end subroutine

        subroutine unresolved(i,j,cause,first,last_opening)
            integer, intent(in) :: i,j,first,last_opening
            character(*), intent(in) :: cause
            associate(x=>sites(i),y=>sites(j))
                call report(nodes(x%action),array_issue(records(x%action)%effects%subjects(x%subject)%token, &
                    cause,first,last_opening))
                if (i==j) return
                call report(nodes(y%action),array_issue(records(y%action)%effects%subjects(y%subject)%token, &
                    cause,first,last_opening))
            end associate
        end subroutine

        ! Search within a single iteration. Do not cross the header or
        ! leave this loop and re-enter it. An intervening definite write
        ! to the same element cuts only the path containing that write.
        logical function path(start,finish,opening,site,uncertain) result(found)
            integer, intent(in) :: start,finish,opening,site
            logical, intent(inout) :: uncertain
            integer :: front,tail,current,owner,edge,first,closing,next
            found=.false.
            first=header(opening)
            closing=idx%scopes(opening)%closing
            seen=.false.
            queue(1)=start
            seen(start)=.true.
            front=1
            tail=1
            do while(front<=tail)
                current=queue(front)
                front=front+1
                if (records(current)%gap) uncertain=.true.
                ! A read can be overwritten by its own assignment.
                if (current/=start.or..not.sites(site)%write) then
                    if (overwritten(current,site,opening,uncertain)) cycle
                end if
                if (g%actions(current)%kind==stmt_goto) uncertain=.true.
                owner=forward%owner(current)
                edge=forward%first(owner)
                if (current<g%blocks(owner)%last) edge=-1
                do while(edge/=0)
                    if (edge<0) then
                        next=current+1
                        edge=0
                    else
                        next=g%blocks(g%edges(edge)%target)%first
                        edge=forward%next(edge)
                    end if
                    if (next==finish) then
                        found=.true.
                        cycle
                    end if
                    if (next<=first) cycle
                    if (seen(next).or.g%actions(next)%statement>closing) cycle
                    tail=tail+1
                    queue(tail)=next
                    seen(next)=.true.
                end do
            end do
        end function

        logical function overwritten(action,site,opening,uncertain) result(kill)
            integer, intent(in) :: action,site,opening
            logical, intent(inout) :: uncertain
            integer :: w,relation
            kill=.false.
            w=records(action)%writer
            if (w==0) return
            associate(x=>records(action)%effects,y=>records(sites(site)%action)%effects)
                if (x%subjects(sites(w)%subject)%root%declaration_token/= &
                    y%subjects(sites(site)%subject)%root%declaration_token) return
                relation=iteration_overlap(idx,x,sites(w)%subject,y,sites(site)%subject,opening)
            end associate
            if (relation==overlap_unknown) uncertain=.true.
            kill=relation==overlap_shared
        end function

        subroutine append_edge(i,j,d,uncertain)
            integer, intent(in) :: i,j
            type(distance_info), intent(inout) :: d
            logical, intent(in) :: uncertain
            type(data_edge), allocatable :: more(:)
            if (used==size(edges)) then
                allocate(more(max(16,2*used)))
                more(:used)=edges
                call move_alloc(more,edges)
            end if
            used=used+1
            associate(out=>edges(used),x=>sites(i),y=>sites(j))
                out%source=x%action
                out%target=y%action
                associate(u=>records(x%action)%effects%subjects(x%subject),v=>records(y%action)%effects%subjects(y%subject))
                    out%source_token=u%token
                    out%target_token=v%token
                    out%declaration=u%root%declaration_token
                    out%token=v%token
                    if (y%write) then
                        out%write_token=v%token
                        out%kind=merge('WAW','WAR',x%write)
                        if (.not.x%write) out%token=u%token
                    end if
                end associate
                out%unknown=uncertain
                call move_alloc(d%axes,out%axes)
            end associate
        end subroutine
    end subroutine
end submodule array_dependencies
