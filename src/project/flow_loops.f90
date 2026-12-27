! Single-entry cycles in the reachable CFG, independent of source syntax.
module flow_loops
    use control_flow, only: flow_graph, reachable
    use flow_dominance, only: dominance_info
    implicit none
    private
    public :: loop_info, natural_loop, analyze_loops

    type natural_loop
        integer :: header=0, parent=0, depth=1
        integer, allocatable :: blocks(:),latches(:),exits(:)
    end type
    type loop_info
        type(natural_loop), allocatable :: loops(:)
        ! Headers and parents use CFG block IDs. Exits index the original
        ! edges so their labels and multiplicity survive the analysis.
        integer, allocatable :: by_header(:)
        logical, allocatable :: back(:),leaves(:)
        logical :: irreducible=.false.
    end type
contains
    subroutine analyze_loops(g,dom,info)
        type(flow_graph), intent(in) :: g
        type(dominance_info), intent(in) :: dom
        type(loop_info), intent(out) :: info
        integer, allocatable :: pred(:),succ(:),previous(:),following(:),degree(:),queue(:),seen(:)
        integer, allocatable :: latches(:),exits(:),owner(:)
        integer :: n,m,i,j,h,k,b,e,p,t,head,tail,nl,ne,lo,hi

        if (.not.dom%complete) return
        call dom%back_edges(g,info%back)
        n=size(g%blocks)
        m=size(g%edges)
        allocate(pred(n),succ(n),degree(n),seen(n),owner(n),info%by_header(n),source=0)
        allocate(previous(m),following(m),queue(n),latches(n),exits(m))
        allocate(info%leaves(m),source=.false.)
        do e=m,1,-1
            b=g%edges(e)%source
            if (g%blocks(b)%reach/=reachable) cycle
            t=g%edges(e)%target
            previous(e)=pred(t)
            pred(t)=e
            following(e)=succ(b)
            succ(b)=e
            if (info%back(e)) then
                info%by_header(t)=1
            else
                degree(t)=degree(t)+1
            end if
        end do

        ! All edges returning to one header describe one loop, even if
        ! CYCLE and normal iteration take different paths back to it.
        allocate(info%loops(count(info%by_header/=0)))
        k=0
        do h=1,n
            if (info%by_header(h)==0) cycle
            k=k+1
            info%by_header(h)=k
            head=2
            tail=1
            queue(1)=h
            nl=0
            e=pred(h)
            do while(e/=0)
                b=g%edges(e)%source
                if (info%back(e).and.seen(b)/=h) then
                    nl=nl+1
                    latches(nl)=b
                    call include_block(b)
                end if
                e=previous(e)
            end do
            ! Walk backwards from the latches, stopping at the header.
            ! This excludes paths that can only leave the loop.
            seen(h)=h
            do while(head<=tail)
                e=pred(queue(head))
                head=head+1
                do while(e/=0)
                    b=g%edges(e)%source
                    if (seen(b)/=h) call include_block(b)
                    e=previous(e)
                end do
            end do
            ! Enumerate the members in block order for stable reports.
            lo=minval(queue(:tail))
            hi=maxval(queue(:tail))
            queue(:tail)=pack([(j,j=lo,hi)],seen(lo:hi)==h)
            ne=0
            do i=1,tail
                e=succ(queue(i))
                do while(e/=0)
                    if (seen(g%edges(e)%target)/=h) then
                        ne=ne+1
                        exits(ne)=e
                        info%leaves(e)=.true.
                    end if
                    e=following(e)
                end do
            end do
            associate(loop=>info%loops(k))
                loop%header=h
                loop%blocks=queue(:tail)
                loop%latches=latches(:nl)
                loop%exits=exits(:ne)
            end associate
        end do

        ! Natural loops with distinct headers are disjoint or nested.
        ! Choose the smallest containing loop, regardless of source order.
        do i=1,k
            associate(loop=>info%loops(i))
                do j=1,size(loop%blocks)
                    b=loop%blocks(j)
                    t=info%by_header(b)
                    if (t==0.or.t==i) cycle
                    info%loops(t)%depth=info%loops(t)%depth+1
                    p=owner(b)
                    if (p/=0) then
                        if (size(info%loops(p)%blocks)<size(loop%blocks)) cycle
                    end if
                    owner(b)=i
                    info%loops(t)%parent=loop%header
                end do
            end associate
        end do

        ! Removing the dominance back edges should leave a DAG. If any
        ! cycle remains, natural loops alone cannot describe all repetition.
        head=1
        tail=0
        do b=1,n
            if (degree(b)/=0.or.g%blocks(b)%reach/=reachable) cycle
            tail=tail+1
            queue(tail)=b
        end do
        do while(head<=tail)
            e=succ(queue(head))
            head=head+1
            do while(e/=0)
                if (.not.info%back(e)) then
                    t=g%edges(e)%target
                    degree(t)=degree(t)-1
                    if (degree(t)==0) then
                        tail=tail+1
                        queue(tail)=t
                    end if
                end if
                e=following(e)
            end do
        end do
        info%irreducible=any(degree>0)
    contains
        subroutine include_block(id)
            integer, intent(in) :: id
            seen(id)=h
            if (id==h) return
            tail=tail+1
            queue(tail)=id
        end subroutine
    end subroutine
end module flow_loops
