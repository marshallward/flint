! Read command words and present help and shell completions.
module cli_help
    use iso_fortran_env, only: output_unit, error_unit
    use termination, only: exit_status
    use formatting, only: rules
    use flint_standards, only: catalog
    implicit none
    private
    public :: argument, candidates, usage
contains
    function argument(k) result(value)
        integer, intent(in) :: k
        character(:), allocatable :: value
        integer :: length
        call get_command_argument(k, length=length)
        allocate(character(length) :: value)
        call get_command_argument(k, value=value)
    end function

    subroutine find_help(out)
        integer, intent(in) :: out
        write(out,'(a)') 'Usage: flint find NAME [OPTIONS] [PATH...]', '', &
            'Find whole identifiers or component chains in Fortran source.', &
            'Directories are searched recursively. PATH defaults to ".".', '', &
            'Examples:', &
            '  flint find temperature src/', &
            '  flint find GV%ke -C 2 src/', &
            '  flint find GV%ke -DDEBUG -I include --json src/', '', &
            'Matching ignores case, comments and strings. GV%ke also matches', &
            'gv % KE and chains split across continuation lines. Names match', &
            'by spelling, even when they refer to different declarations.', '', &
            'Output:', &
            '  -C, --context N   Show N lines before and after each match', &
            '  --json            One JSON object per match, without context', '', &
            'Source selection:', &
            '  --exclude PATH    Skip a file or directory (repeatable)', &
            '  --cpp             Search active branches only (default: all branches)', &
            '  -DNAME[=VALUE]    Define a macro and enable --cpp', &
            '  -UNAME            Undefine a macro and enable --cpp', &
            '  -I, --include DIR Search for headers in DIR and enable --cpp', &
            '  --no-standard     Allow Q exponents (--standard is the default)', '', &
            'Exit status: 0 = match, 1 = no matches, 2 = error.'
    end subroutine

    include 'help.inc'

    include 'completion.inc'
end module cli_help
