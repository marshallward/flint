! Each image publishes its mean before reading the next station in the ring.
module network
    implicit none
    private
    public :: compare_neighbor
    real :: published[*]
contains
    subroutine compare_neighbor(local, difference)
        real, intent(in) :: local
        real, intent(out) :: difference
        integer :: neighbor

        neighbor = mod(this_image(), num_images()) + 1
        published = local
        sync images(*)
        difference = published[neighbor] - local
        sync images(*)
    end subroutine
end module
