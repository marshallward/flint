! Image control and NOTIFY WAIT: positional operands precede options.
module image_syntax
    use declarations, only: span
    use semantic_views, only: semantic_source
    use token_syntax, only: token_word, closing, next_field
    use flint_statements, only: stmt_change, stmt_critical, stmt_end_construct, stmt_sync_all, stmt_sync_memory, &
        stmt_sync_images, stmt_sync_team, stmt_form_team, stmt_lock, stmt_unlock, stmt_event_post, stmt_event_wait, &
        stmt_notify_wait
    use flint_roles, only: role_image_set, role_team, role_team_number, role_team_variable, role_lock_variable, &
        role_event_variable, role_notify_variable, role_team_association, role_stat, role_errmsg, role_acquired_lock, &
        role_until_count, role_new_index
    implicit none
    private
    public :: image_statement, image_operand, read_image
    type image_statement
        integer :: rule = 0
        integer, private :: kind = 0, cursor = -1, last = 0, flags = 0, required = 1, count = 0
    contains
        procedure :: next
        procedure :: complete
    end type
    type image_operand
        type(span) :: tokens, value, coshape
        integer :: role = 0, rule = 0
        logical :: star = .false.
    end type
contains
    function read_image(v, kind, start, last) result(spec)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: kind, start, last
        type(image_statement) :: spec
        integer :: t, r
        spec%kind = kind
        select case (kind)
        case (stmt_change)
            spec%rule = 1112
        case (stmt_end_construct)
            spec%rule = 1114
            spec%required = 0
        case (stmt_critical)
            spec%rule = 1117
            spec%required = 0
        case (stmt_notify_wait)
            spec%rule = 1166
        case (stmt_sync_all)
            spec%rule = 1168
            spec%required = 0
        case (stmt_sync_images)
            spec%rule = 1170
        case (stmt_sync_memory)
            spec%rule = 1172
            spec%required = 0
        case (stmt_sync_team)
            spec%rule = 1173
        case (stmt_event_post)
            spec%rule = 1174
        case (stmt_event_wait)
            spec%rule = 1176
        case (stmt_form_team)
            spec%rule = 1179
            spec%required = 2
        case (stmt_lock)
            spec%rule = 1183
        case (stmt_unlock)
            spec%rule = 1185
        end select
        t = start+1
        select case (token_word(v,start,last))
        case ('sync','event','notify','change','form','end')
            t = t+1
        end select
        r = last
        if (kind == stmt_end_construct .and. t <= last) then
            if (v%hash(last) /= 0) r = r-1
        end if
        if (t > r) then
            spec%cursor = 0
            return
        end if
        if (token_word(v,t,r) /= '(' .or. closing(v,t,r) /= r) return
        spec%cursor = merge(t+1,0,t+1 < r)
        spec%last = r-1
    end function

    logical function complete(self)
        class(image_statement), intent(in) :: self
        complete = self%cursor == 0 .and. self%count >= self%required
    end function

    logical function next(self, v, operand) result(found)
        class(image_statement), intent(inout) :: self
        type(semantic_source), intent(in) :: v
        type(image_operand), intent(out) :: operand
        integer :: cursor, t, last, arrow, bit
        cursor = self%cursor
        found = .false.
        if (.not. next_field(v,cursor,self%last,operand%tokens)) return
        t = operand%tokens%first
        last = operand%tokens%last
        if (self%count < self%required) then
            select case (token_word(v,t+1,last))
            case ('=', '=>')
                return
            end select
            operand%value = operand%tokens
            select case (self%kind)
            case (stmt_sync_images)
                operand%role = role_image_set
                operand%rule = 1171
            case (stmt_change, stmt_sync_team)
                operand%role = role_team
                operand%rule = 1115
            case (stmt_form_team)
                operand%role = merge(role_team_number, role_team_variable, self%count == 0)
                operand%rule = 1180+self%count
            case (stmt_lock, stmt_unlock)
                operand%role = role_lock_variable
                operand%rule = 1186
            case (stmt_event_post, stmt_event_wait)
                operand%role = role_event_variable
                operand%rule = 1175
            case (stmt_notify_wait)
                operand%role = role_notify_variable
                operand%rule = 1167
            end select
            operand%star = token_word(v,t,last) == '*'
            if (operand%star .and. (self%kind /= stmt_sync_images .or. t /= last)) return
        else if (self%kind == stmt_change .and. token_word(v,t+1,last) == '[' .and. self%flags == 0) then
            arrow = closing(v,t+1,last)+1
            if (v%hash(t) == 0 .or. arrow >= last .or. token_word(v,arrow,last) /= '=>') return
            operand%coshape = span(t+1,arrow-1)
            operand%value = span(arrow+1,last)
            operand%role = role_team_association
            operand%rule = 1113
        else
            if (t+2 > last .or. token_word(v,t+1,last) /= '=') return
            bit = 4
            operand%rule = 1169
            select case (token_word(v,t,last))
            case ('stat')
                operand%role = role_stat
                bit = 1
            case ('errmsg')
                operand%role = role_errmsg
                bit = 2
            case ('acquired_lock')
                if (self%kind /= stmt_lock) return
                operand%role = role_acquired_lock
                operand%rule = 1184
            case ('until_count')
                if (self%kind /= stmt_event_wait .and. self%kind /= stmt_notify_wait) return
                operand%role = role_until_count
                operand%rule = 1178
            case ('new_index')
                if (self%kind /= stmt_form_team) return
                operand%role = role_new_index
                operand%rule = 1182
            case default
                return
            end select
            if (iand(self%flags,bit) /= 0) return
            self%flags = ior(self%flags,bit)
            operand%value = span(t+2,last)
        end if
        self%cursor = cursor
        self%count = self%count+1
        found = .true.
    end function
end module image_syntax
