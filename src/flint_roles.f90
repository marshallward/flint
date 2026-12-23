! Semantic expression roles. Import the named constants for decisions;
! only presentation code needs to turn a role into a spelling.
module flint_roles
    implicit none
    private
    public :: role_label, role_count
    integer, parameter, public :: role_none = 0

    ! Assignments, calls and selectors
    integer, parameter, public :: role_lhs = 1
    integer, parameter, public :: role_rhs = 2
    integer, parameter, public :: role_pointer = 3
    integer, parameter, public :: role_target = 4
    integer, parameter, public :: role_argument = 5
    integer, parameter, public :: role_callee = 6
    integer, parameter, public :: role_selector = 7
    integer, parameter, public :: role_cosubscript = 8
    integer, parameter, public :: role_association = 9
    integer, parameter, public :: role_select_case = 10
    integer, parameter, public :: role_select_source = 11

    ! Control flow
    integer, parameter, public :: role_condition = 12
    integer, parameter, public :: role_mask = 13
    integer, parameter, public :: role_quiet = 14
    integer, parameter, public :: role_stop_code = 15
    integer, parameter, public :: role_pause_code = 16
    integer, parameter, public :: role_return_code = 17
    integer, parameter, public :: role_assigned_label = 18
    integer, parameter, public :: role_label_variable = 19
    integer, parameter, public :: role_goto_index = 20
    integer, parameter, public :: role_case_value = 21
    integer, parameter, public :: role_case_lower = 22
    integer, parameter, public :: role_case_upper = 23
    integer, parameter, public :: role_loop_variable = 24
    integer, parameter, public :: role_loop_start = 25
    integer, parameter, public :: role_loop_end = 26
    integer, parameter, public :: role_loop_step = 27

    ! Declarations and initialization
    integer, parameter, public :: role_kind = 28
    integer, parameter, public :: role_length = 29
    integer, parameter, public :: role_rank = 30
    integer, parameter, public :: role_type_parameter = 31
    integer, parameter, public :: role_type_source = 32
    integer, parameter, public :: role_lower_bound = 33
    integer, parameter, public :: role_upper_bound = 34
    integer, parameter, public :: role_lower_cobound = 35
    integer, parameter, public :: role_upper_cobound = 36
    integer, parameter, public :: role_bind_name = 37
    integer, parameter, public :: role_initializer = 38
    integer, parameter, public :: role_parameter = 39
    integer, parameter, public :: role_data_object = 40
    integer, parameter, public :: role_data_repeat = 41
    integer, parameter, public :: role_data_value = 42

    ! Allocation and image control
    integer, parameter, public :: role_allocate = 43
    integer, parameter, public :: role_deallocate = 44
    integer, parameter, public :: role_nullify = 45
    integer, parameter, public :: role_stat = 46
    integer, parameter, public :: role_errmsg = 47
    integer, parameter, public :: role_source = 48
    integer, parameter, public :: role_mold = 49
    integer, parameter, public :: role_image_set = 50
    integer, parameter, public :: role_team = 51
    integer, parameter, public :: role_team_number = 52
    integer, parameter, public :: role_team_variable = 53
    integer, parameter, public :: role_team_association = 54
    integer, parameter, public :: role_new_index = 55
    integer, parameter, public :: role_lock_variable = 56
    integer, parameter, public :: role_acquired_lock = 57
    integer, parameter, public :: role_event_variable = 58
    integer, parameter, public :: role_notify_variable = 59
    integer, parameter, public :: role_notify = 60
    integer, parameter, public :: role_until_count = 61

    ! Input and output
    integer, parameter, public :: role_input = 62
    integer, parameter, public :: role_output = 63
    integer, parameter, public :: role_unit = 64
    integer, parameter, public :: role_format = 65
    integer, parameter, public :: role_fmt = 66
    integer, parameter, public :: role_id = 67
    integer, parameter, public :: role_wait_id = 68
    integer, parameter, public :: role_inquiry_result = 69
    integer, parameter, public :: role_iostat = 70
    integer, parameter, public :: role_iomsg = 71
    integer, parameter, public :: role_newunit = 72
    integer, parameter, public :: role_iolength = 73
    integer, parameter, public :: role_file = 74
    integer, parameter, public :: role_size = 75
    integer, parameter, public :: role_rec = 76
    integer, parameter, public :: role_pos = 77
    integer, parameter, public :: role_advance = 78
    integer, parameter, public :: role_asynchronous = 79
    integer, parameter, public :: role_blank = 80
    integer, parameter, public :: role_decimal = 81
    integer, parameter, public :: role_delim = 82
    integer, parameter, public :: role_pad = 83
    integer, parameter, public :: role_round = 84
    integer, parameter, public :: role_sign = 85
    integer, parameter, public :: role_access = 86
    integer, parameter, public :: role_action = 87
    integer, parameter, public :: role_encoding = 88
    integer, parameter, public :: role_form = 89
    integer, parameter, public :: role_position = 90
    integer, parameter, public :: role_recl = 91
    integer, parameter, public :: role_status = 92
    integer, parameter, public :: role_convert = 93
    integer, parameter, public :: role_direct = 94
    integer, parameter, public :: role_exist = 95
    integer, parameter, public :: role_formatted = 96
    integer, parameter, public :: role_name = 97
    integer, parameter, public :: role_named = 98
    integer, parameter, public :: role_nextrec = 99
    integer, parameter, public :: role_number = 100
    integer, parameter, public :: role_opened = 101
    integer, parameter, public :: role_pending = 102
    integer, parameter, public :: role_read = 103
    integer, parameter, public :: role_readwrite = 104
    integer, parameter, public :: role_sequential = 105
    integer, parameter, public :: role_stream = 106
    integer, parameter, public :: role_unformatted = 107
    integer, parameter, public :: role_write = 108
    integer, parameter, public :: role_leading_zero = 109

    integer, parameter :: role_count = role_leading_zero
    character(16), parameter :: role_label(0:role_count) = [character(16) :: &
        'none', 'lhs', 'rhs', 'pointer', 'target', 'argument', 'callee', 'selector', 'cosubscript', 'association', &
        'select_case', 'select_source', 'condition', 'mask', 'quiet', 'stop_code', 'pause_code', 'return_code', &
        'assigned_label', 'label_variable', 'goto_index', 'case_value', 'case_lower', 'case_upper', 'loop_variable', &
        'loop_start', 'loop_end', 'loop_step', 'kind', 'length', 'rank', 'type_parameter', 'type_source', &
        'lower_bound', 'upper_bound', 'lower_cobound', 'upper_cobound', 'bind_name', 'initializer', 'parameter', &
        'data_object', 'data_repeat', 'data_value', 'allocate', 'deallocate', 'nullify', 'stat', 'errmsg', 'source', &
        'mold', 'image_set', 'team', 'team_number', 'team_variable', 'team_association', 'new_index', 'lock_variable', &
        'acquired_lock', 'event_variable', 'notify_variable', 'notify', 'until_count', 'input', 'output', 'unit', &
        'format', 'fmt', 'id', 'wait_id', 'inquiry_result', 'iostat', 'iomsg', 'newunit', 'iolength', 'file', 'size', &
        'rec', 'pos', 'advance', 'asynchronous', 'blank', 'decimal', 'delim', 'pad', 'round', 'sign', 'access', &
        'action', 'encoding', 'form', 'position', 'recl', 'status', 'convert', 'direct', 'exist', 'formatted', 'name', &
        'named', 'nextrec', 'number', 'opened', 'pending', 'read', 'readwrite', 'sequential', 'stream', 'unformatted', &
        'write', 'leading_zero']
end module flint_roles
