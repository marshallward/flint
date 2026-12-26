! Project-wide unit indices. Navigation and documentation share edge
! ordering and duplicate suppression, independently of output format.
module call_graph
    implicit none
    private
    public :: call_node, adjacency, connect
    type adjacency
        integer :: count = 0
        integer, allocatable :: ids(:)
    contains
        procedure :: insert
    end type
    type call_node
        character(:), allocatable :: key, label
        logical :: root = .false.
        type(adjacency) :: calls, callers
    end type
contains
    subroutine insert(self, position, id)
        class(adjacency), intent(inout) :: self
        integer, intent(in) :: position, id
        integer, allocatable :: larger(:)
        integer :: n

        n = self%count
        if (.not. allocated(self%ids)) allocate(self%ids(4))
        if (n == size(self%ids)) then
            allocate(larger(2*n))
            larger(:n) = self%ids
            call move_alloc(larger, self%ids)
        end if
        if (position <= n) self%ids(position+1:n+1) = self%ids(position:n)
        self%ids(position) = id
        self%count = n + 1
    end subroutine insert

    subroutine connect(nodes, caller, callee)
        class(call_node), intent(inout) :: nodes(:)
        integer, intent(in) :: caller, callee
        integer :: i, limit, middle
        ! Two local aliases can resolve to the same procedure. Keep the
        ! forward list unique and ordered for deterministic edge output.
        associate(a => nodes(caller), b => nodes(callee))
            ! Find the first matching key. Distinct targets can share a
            ! label, so preserve discovery order within each equal run.
            i = 1
            limit = a%calls%count + 1
            do while (i < limit)
                middle = i + (limit - i) / 2
                if (nodes(a%calls%ids(middle))%key < b%key) then
                    i = middle + 1
                else
                    limit = middle
                end if
            end do
            do while (i <= a%calls%count)
                if (a%calls%ids(i) == callee) return
                if (nodes(a%calls%ids(i))%key > b%key) exit
                i = i + 1
            end do
            call a%calls%insert(i, callee)
            i = b%callers%count + 1
            call b%callers%insert(i, caller)
        end associate
    end subroutine connect
end module
