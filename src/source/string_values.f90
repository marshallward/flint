! Each element of a path or name array owns its own length and storage.
module string_values
    implicit none
    private
    type, public :: string
        character(:), allocatable :: value
    end type
end module string_values
