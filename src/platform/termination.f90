! GNU Fortran 10 and 11 lack STOP ..., QUIET=. Keep diagnostics and
! machine-readable output free of runtime-generated STOP messages.
module termination
    use iso_c_binding, only: c_int
    use iso_fortran_env, only: output_unit, error_unit
    implicit none
    private
    public :: exit_status

    interface
        subroutine c_exit(status) bind(c, name='exit')
            import c_int
            integer(c_int), value :: status
        end subroutine
    end interface
contains
    subroutine exit_status(status)
        integer, intent(in) :: status
        ! C exit need not flush the Fortran runtime's own buffers.
        flush(output_unit)
        flush(error_unit)
        call c_exit(int(status,c_int))
    end subroutine
end module
