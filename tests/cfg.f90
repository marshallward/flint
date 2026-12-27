! Exercise the validator independently of the graph builder. Both arms
! of an empty IF may legitimately target the same block.
program test_cfg
    use control_flow, only: flow_graph, reachable, unreachable, unknown_reach
    use flow_dominance, only: dominance_info, analyze_dominance
    use flow_loops, only: loop_info, analyze_loops
    use flint_statements, only: stmt_if, stmt_return
    implicit none
    type(flow_graph) :: g,bad
    type(dominance_info) :: info
    type(loop_info) :: loops
    integer :: i

    allocate(g%blocks(4),g%edges(4),g%actions(3))
    g%blocks(1)%kind='entry'
    g%blocks(4)%kind='exit'
    do i=2,3
        g%blocks(i)%first=i
        g%blocks(i)%last=i
        g%actions(i)%statement=i
        g%actions(i)%first=i
        g%actions(i)%last=i
    end do
    g%actions(2)%kind=stmt_if
    g%actions(3)%kind=stmt_return
    g%edges%source=[1,2,2,3]
    g%edges%target=[2,3,3,4]
    g%edges%kind=[character(16)::'entry','true','false','return']
    call g%analyze()
    if (allocated(g%problem).or.any(g%blocks%reach/=reachable)) error stop 'converging arms'
    call analyze_dominance(g,info)
    if (.not.info%complete.or.any(info%idom/=[0,1,2,3]).or.any(info%ipdom/=[2,3,4,0])) error stop 'converging parents'
    call analyze_loops(g,info,loops)
    if (size(loops%loops)/=0.or.loops%irreducible) error stop 'acyclic graph'
    bad=g
    bad%edges(1)%target=5
    call reject()
    bad%edges(1)%target=1
    call reject()
    bad%edges(4)%source=4
    call reject()
    bad%blocks(3)%first=2
    call reject()
    bad%actions(3)%first=2
    call reject()
    bad%blocks(1)%kind='block'
    call reject()
    bad%edges(3)%kind='true'
    call reject()
    bad%edges(4)%target=2
    call reject()
    bad%edges=bad%edges(:3)
    call reject()
    g%edges(2:3)%target=2
    call g%analyze()
    if (allocated(g%problem).or.any(g%blocks(3:)%reach/=unreachable)) error stop 'nonterminating loop'
    call analyze_dominance(g,info)
    if (.not.info%complete.or.any(info%idom/=[0,1,0,0]).or.any(info%ipdom/=0)) error stop 'no exit path'
    call analyze_loops(g,info,loops)
    if (size(loops%loops)/=1.or.count(loops%back)/=2.or.loops%irreducible) error stop 'parallel self edges'
    associate(loop=>loops%loops(1))
        if (loop%header/=2.or.loop%depth/=1.or.loop%parent/=0) error stop 'self loop'
        if (size(loop%blocks)/=1.or.size(loop%latches)/=1.or.size(loop%exits)/=0) error stop 'duplicate latch'
    end associate
    bad=g
    bad%edges(4)%kind='next'
    call reject()
contains
    subroutine reject()
        call bad%analyze()
        if (.not.allocated(bad%problem)) error stop 'invalid graph accepted'
        if (any(bad%blocks%reach/=unknown_reach)) error stop 'stale reachability'
        call analyze_dominance(bad,info)
        if (info%complete.or.allocated(info%idom).or.allocated(info%ipdom)) error stop 'stale dominance'
        call analyze_loops(bad,info,loops)
        if (allocated(loops%loops)) error stop 'stale loops'
        bad=g
    end subroutine
end program
