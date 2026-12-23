! Project name sets keep insertion order so an object slot remains stable
! as the set grows. Sort only sets whose positions are no longer referenced.
module project_names
    use bulk_scanner, only: bucket
    use preprocessing, only: string
    implicit none
    private
    public :: names, name_index, sort_names

    type name_index
        integer, allocatable :: slot(:)
    end type

    type names
        type(string), allocatable :: list(:)
        type(name_index), allocatable :: index
        integer :: n = 0
    contains
        procedure :: add, has, locate
    end type
contains
    logical function has(self,name)
        class(names), intent(in) :: self
        character(*), intent(in) :: name
        has = self%locate(name) /= 0
    end function

    ! Keep stable insertion order and exact Fortran string equality.
    ! Tiny sets (most USE lists and argument lists) need no extra allocation.
    integer function locate(self,name) result(idx)
        class(names), intent(in) :: self
        character(*), intent(in) :: name
        integer :: i
        if (allocated(self%index)) then
            associate(slots => self%index%slot)
                i = bucket(name, size(slots))
                do
                    idx = slots(i)
                    if (idx == 0) return
                    if (self%list(idx)%value == name) return
                    i = mod(i, size(slots)) + 1
                end do
            end associate
        end if
        do i=1,self%n
            if (self%list(i)%value == name) then
                idx = i
                return
            end if
        end do
        idx = 0
    end function

    subroutine index_name(items,j)
        class(names), intent(inout) :: items
        integer, intent(in) :: j
        integer :: i
        associate(slots => items%index%slot)
            i = bucket(items%list(j)%value, size(slots))
            do while(slots(i) /= 0)
                i = mod(i, size(slots)) + 1
            end do
            slots(i) = j
        end associate
    end subroutine

    subroutine reindex(items)
        class(names), intent(inout) :: items
        integer :: i
        if (allocated(items%index)) deallocate(items%index)
        if (items%n < 16) return
        allocate(items%index)
        allocate(items%index%slot(2*size(items%list)+1), source=0)
        do i=1,items%n
            call index_name(items, i)
        end do
    end subroutine

    subroutine add(self,name,position)
        class(names), intent(inout) :: self
        character(*), intent(in) :: name
        integer, optional, intent(out) :: position
        type(string), allocatable :: more(:)
        integer :: i
        i = self%locate(name)
        if (present(position)) position = i
        if (i /= 0) return
        if (.not. allocated(self%list)) allocate(self%list(4))
        if (size(self%list) == self%n) then
            allocate(more(2*self%n))
            do i=1,self%n
                call move_alloc(self%list(i)%value, more(i)%value)
            end do
            call move_alloc(more, self%list)
            call reindex(self)
        end if
        self%n = self%n + 1
        self%list(self%n)%value = name
        if (present(position)) position = self%n
        if (allocated(self%index)) call index_name(self, self%n)
    end subroutine

    subroutine sort_names(items)
        type(names), intent(inout) :: items
        integer :: i,j
        character(:), allocatable :: tmp
        do i=2,items%n
            call move_alloc(items%list(i)%value, tmp)
            j = i
            do while(j > 1)
                if (items%list(j-1)%value <= tmp) exit
                call move_alloc(items%list(j-1)%value, items%list(j)%value)
                j = j - 1
            end do
            call move_alloc(tmp, items%list(j)%value)
        end do
        if (allocated(items%index)) call reindex(items)
    end subroutine
end module project_names
