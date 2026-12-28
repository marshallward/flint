! Direct element accesses in structured loop nests. Distance constrains
! the iterations; CFG paths constrain the ordering within an iteration.
submodule (data_dependencies) array_dependencies
    use control_flow, only: reachable
    use flint_semantics, only: statement_effects, effect_workspace
    use flint_effects, only: effect_read, effect_define, evidence_direct, select_index, select_component, &
        select_unknown, loop_iteration, concurrent_iteration, locality_shared
    use flint_effects, only: evidence_intrinsic, evidence_interface, gap_alias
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
        logical :: gap=.false.
    end type
contains
    module procedure array_edges
        type(action_record), allocatable :: records(:)
        type(access_site), allocatable :: sites(:)
        type(statement_effects) :: r
        type(effect_workspace) :: work
        integer, allocatable :: head(:),block(:),succ(:),link(:),header(:),queue(:)
        logical, allocatable :: seen(:)
        integer :: m,a,b,e,j,k,s,last,n,used,gaps
        logical :: condition

        m=size(g%actions)
        allocate(records(m),sites(m),queue(m),seen(m),link(size(g%edges)))
        allocate(head(size(idx%context%hash)),block(m),succ(size(g%blocks)),header(size(idx%items)),source=0)
        do e=1,size(g%edges)
            b=g%edges(e)%source
            link(e)=succ(b)
            succ(b)=e
        end do
        n=0
        last=0
        do b=2,size(g%blocks)
            if (g%blocks(b)%reach/=reachable.or.g%blocks(b)%first==0) cycle
            do a=g%blocks(b)%first,g%blocks(b)%last
                block(a)=b
                s=g%actions(a)%statement
                if (g%actions(a)%kind==stmt_do) header(s)=a
                if (s/=last) call idx%statement_effects(s,r,work,concurrent_controls=.true.)
                last=s
                do j=1,r%count
                    call capture(a,j)
                end do
                condition=g%actions(a)%kind==stmt_if_stmt
                gaps=r%storage_gaps(condition)
                records(a)%gap=gaps/=0.or.nodes(a)%array_unknown
                nodes(a)%element_write=records(a)%writer/=0.and.gaps==0
                nodes(a)%ieee_gap=merge(r%ieee_condition,r%ieee_action,condition)
                if (nodes(a)%ieee_gap) nodes(a)%action=a
                nodes(a)%alias_gap=gaps==gap_alias
            end do
        end do
        used=size(edges)
        do j=1,n
            ! A single write may revisit the same element, e.g. a(i)
            ! inside an outer k loop. Flag an unconstrained self pair.
            if (sites(j)%write) call compare(j,j)
            k=sites(j)%previous
            do while(k/=0)
                if (sites(j)%write.or.sites(k)%write) call compare(k,j)
                k=sites(k)%previous
            end do
        end do
        if (used<size(edges)) edges=edges(:used)
    contains
        subroutine report(action,issue)
            integer, intent(in) :: action
            type(array_issue), intent(in) :: issue
            integer :: k
            associate(item=>nodes(action))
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
            end associate
        end subroutine

        subroutine capture(action,event)
            integer, intent(in) :: action,event
            type(access_site), allocatable :: more(:)
            integer :: id,t,l,root,file,token
            logical :: write
            associate(ev=>r%events(event),act=>g%actions(action),rec=>records(action))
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
                    nodes(action)%action=action
                    nodes(action)%array_access=.true.
                    root=o%root%declaration_token
                    ! An intrinsic such as ABS can read a selected element
                    ! in a mask. Only direct assignments qualify as writers.
                    if (o%indirect.or.iand(o%root%attributes,is_pointer)/=0) then
                        call report(action,array_issue(t,'array-pointer'))
                        return
                    end if
                    if (iand(o%root%attributes,is_target)/=0) then
                        call report(action,array_issue(t,'array-target'))
                        return
                    end if
                    if (ev%evidence==evidence_interface) then
                        call report(action,array_issue(t,'array-call-argument'))
                        return
                    end if
                    if (ev%evidence/=evidence_direct.and.(write.or.ev%evidence/=evidence_intrinsic)) then
                        call report(action,array_issue(t,'array-effect'))
                        return
                    end if
                    if (root<=0.or.root>size(head).or.o%alias/=0.or.o%storage_group/=0.or.o%image/=0.or. &
                        (o%locality/=0.and.o%locality/=locality_shared)) then
                        call report(action,array_issue(t,'array-storage'))
                        return
                    end if
                    if (ev%possible.or.ev%masked.or.(write.and.act%kind/=stmt_assignment)) then
                        call report(action,array_issue(t,'array-effect'))
                        return
                    end if
                    if (o%rank/=0) then
                        call report(action,array_issue(t,'array-rank'))
                        return
                    end if
                    if (o%root%object_slot/=0) then
                        file=0
                        token=0
                        if (present(file_id).and.associated(idx%lookup)) then
                            call idx%lookup%object_origin(o%root%object_owner,o%root%object_slot,file,token)
                            if (file/=file_id) token=0
                        end if
                        if (token/=root) then
                            call report(action,array_issue(t,'array-storage'))
                            return
                        end if
                    end if
                    do l=o%first,o%last
                        associate(part=>r%selections(l))
                            if (part%kind==select_component) cycle
                            if (part%kind==select_index.and.(part%index_token/=0.or.part%bounds%stride/=0)) cycle
                            call report(action,array_issue(t,'array-subscript-unknown'))
                            return
                        end associate
                    end do
                    ! Bounds are evaluated before the iterations. A mask
                    ! reads elements in the same index space as the body.
                    if (act%kind==stmt_do.and.o%role/=role_mask) then
                        call report(action,array_issue(t,'array-bound'))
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
                        call report(action,array_issue(t,'array-outside-loop'))
                        return
                    end if
                    if (.not.allocated(rec%effects)) allocate(rec%effects,source=r)
                    if (n==size(sites)) then
                        allocate(more(2*n))
                        more(:n)=sites
                        call move_alloc(more,sites)
                    end if
                    n=n+1
                    sites(n)=access_site(action,id,head(root),write)
                    head(root)=n
                    if (write) rec%writer=n
                end associate
            end associate
        end subroutine

        subroutine compare(i,j)
            integer, intent(in) :: i,j
            type(distance_info) :: d
            integer :: x,y,inner,axis,from,to,carry,common
            logical :: uncertain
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
            if (d%status==distance_disjoint) return
            if (d%status/=distance_candidate) then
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
            uncertain=records(x)%gap.or.records(y)%gap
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

        subroutine unresolved(i,j,cause,first,last_opening)
            integer, intent(in) :: i,j,first,last_opening
            character(*), intent(in) :: cause
            associate(x=>sites(i),y=>sites(j))
                call report(x%action,array_issue(records(x%action)%effects%subjects(x%subject)%token,cause,first,last_opening))
                if (i==j) return
                call report(y%action,array_issue(records(y%action)%effects%subjects(y%subject)%token,cause,first,last_opening))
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
                owner=block(current)
                edge=succ(owner)
                if (current<g%blocks(owner)%last) edge=-1
                do while(edge/=0)
                    if (edge<0) then
                        next=current+1
                        edge=0
                    else
                        next=g%blocks(g%edges(edge)%target)%first
                        edge=link(edge)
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
    end procedure
end submodule array_dependencies
