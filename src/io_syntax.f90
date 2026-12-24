! I/O statements have three distinct lists: controls, transfer items
! and (within a transfer item) implied DOs. Keep stars and labels in
! the grammar even when there is no expression to evaluate.
module io_syntax
    use declarations, only: span
    use semantic_views, only: semantic_source
    use token_syntax, only: token_word, closing, separator, next_field
    use flint_statements, only: stmt_open, stmt_close, stmt_read, stmt_write, stmt_print, stmt_wait, &
        stmt_backspace, stmt_endfile, stmt_rewind, stmt_flush, stmt_inquire
    use flint_roles, only: role_none, role_unit, role_format, role_fmt, role_id, role_wait_id, role_iostat, &
        role_iomsg, role_newunit, role_iolength, role_file, role_inquiry_result, role_input, role_output, &
        role_size, role_rec, role_pos, role_advance, role_asynchronous, role_blank, role_decimal, role_delim, &
        role_pad, role_round, role_sign, role_access, role_action, role_encoding, role_form, role_position, &
        role_recl, role_status, role_convert, role_direct, role_exist, role_formatted, role_name, role_named, &
        role_nextrec, role_number, role_opened, role_pending, role_read, role_readwrite, role_sequential, &
        role_stream, role_unformatted, role_write, role_leading_zero
    implicit none
    private
    public :: io_statement, io_control, read_io
    type io_statement
        integer :: rule = 0, control_rule = 0, transfer = role_none
        type(span) :: items
        integer, private :: kind = 0, cursor = -1, last = 0, position = 0
    contains
        procedure :: next
        procedure :: complete
    end type
    type io_control
        type(span) :: tokens, value
        integer :: role = role_none
        logical :: expression = .true.
    end type
contains
    function read_io(v, kind, start, last) result(io)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: kind, start, last
        type(io_statement) :: io
        integer :: t, r
        io%kind = kind
        t = start+1
        select case (kind)
        case (stmt_open)
            io%rule = 1204
        case (stmt_close)
            io%rule = 1208
        case (stmt_read, stmt_write, stmt_print)
            io%rule = 1210
            if (kind == stmt_write) io%rule = 1211
            if (kind == stmt_print) io%rule = 1212
            io%transfer = merge(role_input, role_output, kind == stmt_read)
        case (stmt_wait)
            io%rule = 1222
        case (stmt_backspace)
            io%rule = 1224
        case (stmt_endfile)
            io%rule = 1225
            if (token_word(v,start,last) == 'end') t = t+1
        case (stmt_rewind)
            io%rule = 1226
        case (stmt_flush)
            io%rule = 1228
        case (stmt_inquire)
            io%rule = 1230
        end select
        if (t > last) return
        if (kind == stmt_print .or. (kind == stmt_read .and. token_word(v,t,last) /= '(')) then
            r = separator(v,t,last,',')
            if (r <= t .or. r == last) return
            io%control_rule = 1215
            io%cursor = t
            io%last = r-1
            if (r < last) io%items = span(r+1,last)
        else if (token_word(v,t,last) == '(') then
            r = closing(v,t,last)
            if (r <= t+1) return
            io%control_rule = io%rule+1
            if (kind == stmt_read .or. kind == stmt_write) io%control_rule = 1213
            if (io%rule >= 1224 .and. io%rule <= 1226) io%control_rule = 1227
            if (kind == stmt_inquire .and. token_word(v,t+1,last) == 'iolength' .and. token_word(v,t+2,last) == '=') then
                io%transfer = role_output
                io%control_rule = 0
                if (r == last) return
            end if
            if (r < last) then
                if (io%transfer == role_none) return
                io%items = span(r+1,last)
            end if
            io%cursor = t+1
            io%last = r-1
        else
            select case (kind)
            case (stmt_backspace, stmt_endfile, stmt_rewind, stmt_flush)
                io%control_rule = 1202
                io%cursor = t
                io%last = last
            end select
        end if
    end function

    logical function complete(self)
        class(io_statement), intent(in) :: self
        complete = self%cursor == 0
    end function

    logical function next(self, v, control) result(found)
        class(io_statement), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        type(io_control), intent(out) :: control
        integer :: cursor, t, last, role
        found = .false.
        cursor = self%cursor
        if (.not. next_field(v,cursor,self%last,control%tokens)) return
        if (self%control_rule == 0 .and. cursor /= 0) return
        t = control%tokens%first
        last = control%tokens%last
        self%position = self%position+1
        if (self%control_rule == 1215) then
            role = role_format
        else if (token_word(v,t+1,last) /= '=') then
            if (self%position > 2) return
            if (self%position == 2 .and. self%control_rule /= 1213) return
            role = merge(role_unit,role_format,self%position == 1)
        else
            if (t+2 > last) return
            select case (token_word(v,t,last))
            case ('err', 'end', 'eor', 'nml')
                control%expression = .false.
                role = role_none
            case ('unit')
                role = role_unit
            case ('fmt')
                role = role_fmt
            case ('id')
                role = merge(role_wait_id,role_id,self%kind == stmt_wait .or. self%kind == stmt_inquire)
            case ('iostat')
                role = role_iostat
            case ('iomsg')
                role = role_iomsg
            case ('newunit')
                role = role_newunit
            case ('iolength')
                role = role_iolength
            case ('file')
                role = role_file
            case default
                role = io_specifier(token_word(v,t,last))
                if (role == role_none) return
                if (self%kind == stmt_inquire) role = role_inquiry_result
            end select
            t = t+2
        end if
        if (t == last .and. token_word(v,t,last) == '*') control%expression = .false.
        control%role = role
        control%value = span(t,last)
        self%cursor = cursor
        found = .true.
    end function
    integer function io_specifier(keyword) result(specifier)
        character(*), intent(in) :: keyword

        select case (keyword)
        case ('size')
            specifier = role_size
        case ('rec')
            specifier = role_rec
        case ('pos')
            specifier = role_pos
        case ('advance')
            specifier = role_advance
        case ('asynchronous')
            specifier = role_asynchronous
        case ('blank')
            specifier = role_blank
        case ('decimal')
            specifier = role_decimal
        case ('delim')
            specifier = role_delim
        case ('pad')
            specifier = role_pad
        case ('round')
            specifier = role_round
        case ('sign')
            specifier = role_sign
        case ('access')
            specifier = role_access
        case ('action')
            specifier = role_action
        case ('encoding')
            specifier = role_encoding
        case ('form')
            specifier = role_form
        case ('position')
            specifier = role_position
        case ('recl')
            specifier = role_recl
        case ('status')
            specifier = role_status
        case ('convert')
            specifier = role_convert
        case ('direct')
            specifier = role_direct
        case ('exist')
            specifier = role_exist
        case ('formatted')
            specifier = role_formatted
        case ('name')
            specifier = role_name
        case ('named')
            specifier = role_named
        case ('nextrec')
            specifier = role_nextrec
        case ('number')
            specifier = role_number
        case ('opened')
            specifier = role_opened
        case ('pending')
            specifier = role_pending
        case ('read')
            specifier = role_read
        case ('readwrite')
            specifier = role_readwrite
        case ('sequential')
            specifier = role_sequential
        case ('stream')
            specifier = role_stream
        case ('unformatted')
            specifier = role_unformatted
        case ('write')
            specifier = role_write
        case ('leading_zero')
            specifier = role_leading_zero
        case default
            specifier = role_none
        end select
    end function io_specifier
end module io_syntax
