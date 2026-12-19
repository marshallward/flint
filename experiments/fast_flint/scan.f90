! Scan an ASCII physical line. Return exclusive offsets for Python slices.
! A negative count asks the caller to retry with the reference scanner.
module fast_flint
    use iso_c_binding, only: c_char, c_int, c_int8_t
    implicit none
    include 'states.inc'
contains
    integer(c_int) function scan(text, n, ends) bind(c)
        integer(c_int), value :: n
        character(c_char), intent(in) :: text(n)
        integer(c_int), intent(out) :: ends(n)
        integer :: i, state, count, last, ch

        scan = -1
        count = 0
        last = 0
        state = s_start
        do i = 1, n
            ch = iachar(text(i))
            state = transit(ch, state)
            if (state == s_end) then
                count = count + 1
                last = i - 1
                ends(count) = last
                state = transit(ch, s_start)
            end if
            if (state == s_cmt) then
                if (text(n) == achar(10)) then
                    count = count + 1
                    ends(count) = n - 1
                end if
                exit
            end if
            ! Leave backtracking, continued strings and errors to Python.
            if (state <= 0) return
        end do
        if (last < n) then
            count = count + 1
            ends(count) = n
        end if
        scan = count
    end function
end module
