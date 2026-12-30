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
    integer, parameter, public :: declaration_gap=17, pointer_gap=18, comma_gap=19, control_gap=20, &
        component_gap=21, power_gap=22, concat_gap=23
    integer, parameter, public :: keyword_case=24
    integer, parameter, public :: split_calls=25
    integer, parameter, public :: symbolic_relations=26
    integer, parameter, public :: split_statements=27
    integer, parameter, public :: expand_tabs=28, comment_indent=29, cpp_indent=30, amp_gap=31, &
        procedure_blanks=32, block_blanks=33
    integer, parameter, public :: paren_gap=34, array_gap=35, slice_gap=36, logical_gap=37, named_gap=38
    integer, parameter, public :: logical_case=39, intrinsic_case=40, identifier_case=41
    integer, parameter, public :: compound_keywords=42, explicit_end=43, declaration_separator=44
    integer, parameter, public :: split_declarations=45, split_expressions=46, split_arguments=47, &
        align_attributes=48, align_initializers=49
    integer, parameter, public :: sort_use=50, sort_only=51, declaration_blank=52
    character(25), parameter :: rules(*) = [character(25) :: &
        'assignment-spacing','operator-spacing','callable-comma-spacing','indentation','real-addition-parentheses', &
        'trailing-whitespace','statement-length','line-length','mixed-indentation','statement-tabs', &
        'blank-lines','final-newline','continuation-indent', &
        'align-declarations','align-assignments','align-comments', &
        'declaration-spacing','pointer-spacing','comma-spacing','control-spacing', &
        'component-spacing','power-spacing','concat-spacing','keyword-case','split-calls','symbolic-relations', &
        'split-statements','expand-tabs','comment-indent','cpp-indent','ampersand-spacing', &
        'procedure-blank-line','block-blank-line','parenthesis-spacing','array-spacing','slice-spacing', &
        'logical-spacing','named-argument-spacing','logical-case','intrinsic-case','identifier-case', &
        'compound-keywords','explicit-end','declaration-separator','split-declarations','split-expressions', &
        'split-arguments','align-attributes','align-initializers','sort-use','sort-only','declaration-blank-line']

    type, public :: protected_unit
        character(:), allocatable :: path,name
    end type

    type policy
        type(protected_unit), allocatable :: protect(:)
        logical :: uppercase(size(rules))=.false.
        integer :: wrap_width(size(rules))=132
        integer :: tab_width=4
        logical :: indent_cases=.true.,flush_labels=.false.,align_open=.false.
        logical :: strict(size(rules))=.false., controls=.false., diff=.false., write_file=.false.
        logical :: module_contents=.false., strict_set=.false., controls_set=.false.
        integer :: width=4, continuation=0, declaration=0
        logical :: enabled(size(rules))=[rules(:statement_tabs)/='',rules(blank_lines:)=='']
        integer :: max_blank_lines=1
        logical :: fix(size(rules))=rules/=rules(trailing).and.rules/=rules(indentation)
        logical :: compact(size(rules))=rules==rules(component_gap).or.rules==rules(power_gap).or.rules==rules(concat_gap) &
            .or.rules==rules(paren_gap).or.rules==rules(array_gap).or.rules==rules(slice_gap).or.rules==rules(named_gap)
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
