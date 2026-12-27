! Immediate dominators of a validated CFG. The same algorithm on the
! reversed edges describes paths that reach the synthetic exit.
module flow_dominance
    use control_flow, only: flow_graph, reachable
    implicit none
    private
    public :: dominance_info, analyze_dominance

    type dominance_info
        ! Zero means no parent. Entry and exit are roots in opposite trees.
        integer, allocatable :: idom(:),ipdom(:)
        logical :: complete=.false.
    contains
        procedure :: back_edges
    end type
    type adjacency
        integer, allocatable :: head(:),link(:),target(:)
    end type
contains
    subroutine analyze_dominance(g,info)
        type(flow_graph), intent(in) :: g
        type(dominance_info), intent(out) :: info
        type(adjacency) :: forward,reverse
        integer :: n,m,finish,i,a,b

        if (allocated(g%problem).or..not.allocated(g%blocks)) return
        n=size(g%blocks)
        allocate(info%idom(n),info%ipdom(n),source=0)
        if (n<2) return
        if (g%blocks(1)%reach/=reachable) return
        finish=n
        if (g%blocks(n)%kind=='unresolved') then
            ! An unknown destination could bypass a proposed dominator.
            if (g%blocks(n)%reach==reachable) return
            finish=n-1
        end if
        m=size(g%edges)
        allocate(forward%head(n),reverse%head(n),source=0)
        allocate(forward%link(m),forward%target(m),reverse%link(m),reverse%target(m))
        do i=1,m
            a=g%edges(i)%source
            b=g%edges(i)%target
            ! A dead predecessor is not a path from entry. Also exclude it
            ! from the reverse traversal even if it jumps straight to exit.
            if (g%blocks(a)%reach/=reachable) cycle
            forward%target(i)=b
            forward%link(i)=forward%head(a)
            forward%head(a)=i
            reverse%target(i)=a
            reverse%link(i)=reverse%head(b)
            reverse%head(b)=i
        end do
        call immediate(1,forward,reverse,info%idom)
        if (g%blocks(finish)%reach==reachable) call immediate(finish,reverse,forward,info%ipdom)
        info%complete=.true.
    end subroutine

    ! A back edge targets a dominator of its source (including itself).
    ! Number the dominator tree once: each subtree is a contiguous interval
    ! ending at its root in postorder. Unreachable blocks have rank zero.
    subroutine back_edges(self,g,back)
        class(dominance_info), intent(in) :: self
        type(flow_graph), intent(in) :: g
        logical, allocatable, intent(out) :: back(:)
        type(adjacency) :: tree
        integer, allocatable :: order(:),rank(:),width(:)
        integer :: i,n,p,b
        if (.not.self%complete) return
        n=size(self%idom)
        allocate(tree%head(n),tree%link(n),tree%target(n),rank(n),order(n),source=0)
        allocate(width(n),source=1)
        do i=2,n
            p=self%idom(i)
            if (p==0) cycle
            tree%target(i)=i
            tree%link(i)=tree%head(p)
            tree%head(p)=i
        end do
        call postorder(1,tree,order,rank,n)
        do i=1,n-1
            b=order(i)
            p=self%idom(b)
            width(p)=width(p)+width(b)
        end do
        allocate(back(size(g%edges)))
        do i=1,size(back)
            b=g%edges(i)%source
            p=g%edges(i)%target
            back(i)=rank(b)>0.and.rank(b)<=rank(p).and.rank(b)>rank(p)-width(p)
        end do
    end subroutine

    ! Cooper, Harvey and Kennedy, "A Simple, Fast Dominance Algorithm".
    ! Visit nodes in reverse postorder; intersect the known predecessor
    ! chains until back edges no longer change any immediate parent.
    subroutine immediate(root,outgoing,incoming,parent)
        integer, intent(in) :: root
        type(adjacency), intent(in) :: outgoing,incoming
        integer, intent(inout) :: parent(:)
        integer, allocatable :: order(:),rank(:)
        integer :: n,i,b,e,p,q,common
        logical :: changed

        allocate(order(size(parent)),rank(size(parent)))
        call postorder(root,outgoing,order,rank,n)
        parent(root)=root
        changed=.true.
        do while(changed)
            changed=.false.
            do i=n-1,1,-1
                b=order(i)
                common=0
                e=incoming%head(b)
                do while(e/=0)
                    p=incoming%target(e)
                    e=incoming%link(e)
                    if (parent(p)==0) cycle
                    if (common==0) then
                        common=p
                    else
                        q=common
                        do while(p/=q)
                            if (rank(p)<rank(q)) then
                                p=parent(p)
                            else
                                q=parent(q)
                            end if
                        end do
                        common=p
                    end if
                end do
                if (parent(b)==common) cycle
                parent(b)=common
                changed=.true.
            end do
        end do
        parent(root)=0
    end subroutine

    ! An explicit stack avoids depending on the process stack limit for
    ! procedures with thousands of blocks. Negative ranks are in progress.
    subroutine postorder(root,edges,order,rank,n)
        integer, intent(in) :: root
        type(adjacency), intent(in) :: edges
        integer, intent(out) :: order(:),rank(:),n
        integer, allocatable :: stack(:),cursor(:)
        integer :: depth,b,e,t
        allocate(stack(size(rank)))
        cursor=edges%head
        rank=0
        n=0
        depth=1
        stack(1)=root
        rank(root)=-1
        do while(depth>0)
            b=stack(depth)
            e=cursor(b)
            if (e==0) then
                n=n+1
                order(n)=b
                rank(b)=n
                depth=depth-1
            else
                cursor(b)=edges%link(e)
                t=edges%target(e)
                if (rank(t)/=0) cycle
                rank(t)=-1
                depth=depth+1
                stack(depth)=t
            end if
        end do
    end subroutine
end module flow_dominance
