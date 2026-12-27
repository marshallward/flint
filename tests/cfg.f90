! Exercise the validator independently of the graph builder. Both arms
! of an empty IF may legitimately target the same block.
program test_cfg
    use control_flow, only: flow_graph, reachable, unreachable, unknown_reach
    use flint_statements, only: stmt_if, stmt_return
    implicit none
    type(flow_graph) :: g,bad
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
    bad=g
    bad%edges(4)%kind='next'
    call reject()
contains
    subroutine reject()
        call bad%analyze()
        if (.not.allocated(bad%problem)) error stop 'invalid graph accepted'
        if (any(bad%blocks%reach/=unknown_reach)) error stop 'stale reachability'
        bad=g
    end subroutine
end program
