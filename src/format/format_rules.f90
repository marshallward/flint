! Rule identifiers index the corresponding names and policy arrays.
module format_rules
    implicit none
    private
    public :: rules, assignment, operators, commas, indentation, addition
    public :: trailing, statement_length, line_length, mixed_indent, statement_tabs

    integer, parameter :: assignment=1, operators=2, commas=3
    integer, parameter :: indentation=4, addition=5
    integer, parameter :: trailing=6, statement_length=7, line_length=8, mixed_indent=9, statement_tabs=10
    character(25), parameter :: rules(*) = [character(25) :: &
        'assignment-spacing','operator-spacing','callable-comma-spacing','indentation','real-addition-parentheses', &
        'trailing-whitespace','statement-length','line-length','mixed-indentation','statement-tabs']
end module format_rules
