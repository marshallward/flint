! Rule identifiers index the corresponding names and policy arrays.
module format_rules
    use iso_fortran_env, only: error_unit, output_unit
    implicit none
    private
    public :: rules, assignment, operators, commas, indentation, addition
    public :: trailing, statement_length, line_length, mixed_indent, statement_tabs
    public :: policy, blank_lines, final_newline

    integer, parameter :: assignment=1, operators=2, commas=3
    integer, parameter :: indentation=4, addition=5
    integer, parameter :: trailing=6, statement_length=7, line_length=8, mixed_indent=9, statement_tabs=10
    integer, parameter :: blank_lines=11, final_newline=12
    integer, parameter, public :: continuation_indent=13
    integer, parameter, public :: align_declarations=14, align_assignments=15, align_comments=16
    character(25), parameter :: rules(*) = [character(25) :: &
        'assignment-spacing','operator-spacing','callable-comma-spacing','indentation','real-addition-parentheses', &
        'trailing-whitespace','statement-length','line-length','mixed-indentation','statement-tabs', &
        'blank-lines','final-newline','continuation-indent', &
        'align-declarations','align-assignments','align-comments']

    type policy
        logical :: strict(size(rules))=.false., controls=.false., diff=.false., write_file=.false.
        logical :: module_contents=.false., strict_set=.false., controls_set=.false.
        integer :: width=4, continuation=0, declaration=0
        logical :: enabled(size(rules))=[rules(:statement_tabs)/='',rules(blank_lines:)=='']
        integer :: max_blank_lines=1
        logical :: fix(size(rules))=rules/=rules(trailing).and.rules/=rules(indentation)
        logical :: only(size(rules))=.false., skip(size(rules))=.false.
        character(:), allocatable :: excluded
    contains
        procedure :: diagnostic_unit
    end type
contains
    integer function diagnostic_unit(self)
        class(policy), intent(in) :: self
        diagnostic_unit=merge(error_unit,output_unit,self%diff)
    end function
end module format_rules
