! Kinds of classified semantic statements, including construct boundaries.
! These are distinct from source keywords: one keyword may start several
! different statements, and some statements have no keyword at all.
module flint_statements
    implicit none
    private
    public :: stmt_label, stmt_count

    ! Unclassified and empty
    integer, parameter, public :: stmt_other = 0
    integer, parameter, public :: stmt_empty = 1

    ! Scoping units and boundaries
    integer, parameter, public :: stmt_program = 2
    integer, parameter, public :: stmt_module = 3
    integer, parameter, public :: stmt_submodule = 4
    integer, parameter, public :: stmt_function = 5
    integer, parameter, public :: stmt_subroutine = 6
    integer, parameter, public :: stmt_procedure = 7
    integer, parameter, public :: stmt_interface = 8
    integer, parameter, public :: stmt_type = 9
    integer, parameter, public :: stmt_block = 10
    integer, parameter, public :: stmt_block_data = 11
    integer, parameter, public :: stmt_end_block_data = 12
    integer, parameter, public :: stmt_contains = 13
    integer, parameter, public :: stmt_end = 14

    ! Specification and declarations
    integer, parameter, public :: stmt_use = 15
    integer, parameter, public :: stmt_import = 16
    integer, parameter, public :: stmt_implicit = 17
    integer, parameter, public :: stmt_declaration = 18
    integer, parameter, public :: stmt_type_parameter = 19
    integer, parameter, public :: stmt_public = 20
    integer, parameter, public :: stmt_private = 21
    integer, parameter, public :: stmt_data = 22
    integer, parameter, public :: stmt_generic = 23
    integer, parameter, public :: stmt_final = 24
    integer, parameter, public :: stmt_parameter = 25
    integer, parameter, public :: stmt_namelist = 26
    integer, parameter, public :: stmt_optional = 27
    integer, parameter, public :: stmt_external = 28
    integer, parameter, public :: stmt_dimension = 29
    integer, parameter, public :: stmt_save = 30
    integer, parameter, public :: stmt_intrinsic = 31
    integer, parameter, public :: stmt_allocatable = 32
    integer, parameter, public :: stmt_asynchronous = 33
    integer, parameter, public :: stmt_bind = 34
    integer, parameter, public :: stmt_codimension = 35
    integer, parameter, public :: stmt_common = 36
    integer, parameter, public :: stmt_contiguous = 37
    integer, parameter, public :: stmt_equivalence = 38
    integer, parameter, public :: stmt_intent = 39
    integer, parameter, public :: stmt_pointer = 40
    integer, parameter, public :: stmt_protected = 41
    integer, parameter, public :: stmt_target = 42
    integer, parameter, public :: stmt_value = 43
    integer, parameter, public :: stmt_volatile = 44
    integer, parameter, public :: stmt_enumerator = 45
    integer, parameter, public :: stmt_sequence = 46

    ! Constructs and single-statement forms
    integer, parameter, public :: stmt_if = 47
    integer, parameter, public :: stmt_do = 48
    integer, parameter, public :: stmt_where = 49
    integer, parameter, public :: stmt_forall = 50
    integer, parameter, public :: stmt_select = 51
    integer, parameter, public :: stmt_associate = 52
    integer, parameter, public :: stmt_critical = 53
    integer, parameter, public :: stmt_change = 54
    integer, parameter, public :: stmt_enum = 55
    integer, parameter, public :: stmt_enumeration = 56
    integer, parameter, public :: stmt_if_stmt = 57
    integer, parameter, public :: stmt_where_stmt = 58
    integer, parameter, public :: stmt_forall_stmt = 59
    integer, parameter, public :: stmt_branch = 60
    integer, parameter, public :: stmt_guard = 61
    integer, parameter, public :: stmt_end_construct = 62

    ! Actions and control transfer
    integer, parameter, public :: stmt_assignment = 63
    integer, parameter, public :: stmt_allocate = 64
    integer, parameter, public :: stmt_deallocate = 65
    integer, parameter, public :: stmt_nullify = 66
    integer, parameter, public :: stmt_call = 67
    integer, parameter, public :: stmt_continue = 68
    integer, parameter, public :: stmt_cycle = 69
    integer, parameter, public :: stmt_exit = 70
    integer, parameter, public :: stmt_return = 71
    integer, parameter, public :: stmt_stop = 72
    integer, parameter, public :: stmt_error_stop = 73
    integer, parameter, public :: stmt_goto = 74
    integer, parameter, public :: stmt_assign = 75
    integer, parameter, public :: stmt_pause = 76
    integer, parameter, public :: stmt_arithmetic_if = 77

    ! Input and output
    integer, parameter, public :: stmt_read = 78
    integer, parameter, public :: stmt_write = 79
    integer, parameter, public :: stmt_print = 80
    integer, parameter, public :: stmt_open = 81
    integer, parameter, public :: stmt_close = 82
    integer, parameter, public :: stmt_inquire = 83
    integer, parameter, public :: stmt_flush = 84
    integer, parameter, public :: stmt_wait = 85
    integer, parameter, public :: stmt_rewind = 86
    integer, parameter, public :: stmt_backspace = 87
    integer, parameter, public :: stmt_endfile = 88
    integer, parameter, public :: stmt_format = 89

    ! Image control and synchronization
    integer, parameter, public :: stmt_lock = 90
    integer, parameter, public :: stmt_unlock = 91
    integer, parameter, public :: stmt_fail_image = 92
    integer, parameter, public :: stmt_form_team = 93
    integer, parameter, public :: stmt_sync_all = 94
    integer, parameter, public :: stmt_sync_images = 95
    integer, parameter, public :: stmt_sync_memory = 96
    integer, parameter, public :: stmt_sync_team = 97
    integer, parameter, public :: stmt_event_post = 98
    integer, parameter, public :: stmt_event_wait = 99
    integer, parameter, public :: stmt_notify_wait = 100

    ! Other statements
    integer, parameter, public :: stmt_entry = 101
    integer, parameter, public :: stmt_include = 102

    integer, parameter :: stmt_count = stmt_include + 1
    character(16), parameter :: stmt_label(0:stmt_count-1) = [character(16) :: &
        'other', 'empty', 'program', 'module', 'submodule', 'function', 'subroutine', 'procedure', 'interface', 'type', &
        'block', 'block-data', 'end-block-data', 'contains', 'end', 'use', 'import', 'implicit', 'declaration', &
        'type-parameter', 'public', 'private', 'data', 'generic', 'final', 'parameter', 'namelist', 'optional', &
        'external', 'dimension', 'save', 'intrinsic', 'allocatable', 'asynchronous', 'bind', 'codimension', 'common', &
        'contiguous', 'equivalence', 'intent', 'pointer', 'protected', 'target', 'value', 'volatile', 'enumerator', &
        'sequence', 'if', 'do', 'where', 'forall', 'select', 'associate', 'critical', 'change', 'enum', 'enumeration', &
        'if-stmt', 'where-stmt', 'forall-stmt', 'branch', 'guard', 'end-construct', 'assignment', 'allocate', &
        'deallocate', 'nullify', 'call', 'continue', 'cycle', 'exit', 'return', 'stop', 'error-stop', 'goto', 'assign', &
        'pause', 'arithmetic-if', 'read', 'write', 'print', 'open', 'close', 'inquire', 'flush', 'wait', 'rewind', &
        'backspace', 'endfile', 'format', 'lock', 'unlock', 'fail-image', 'form-team', 'sync-all', 'sync-images', &
        'sync-memory', 'sync-team', 'event-post', 'event-wait', 'notify-wait', 'entry', 'include']
end module flint_statements
