! Input: UTF-8 source. Output: exclusive byte ends,
! including whitespace and comments. Negative count reports an error byte.
module bulk_scanner
    use iso_c_binding
    implicit none
    include 'states.inc'
    character(*), parameter :: blank = ' ' // achar(9) // achar(11) // achar(12) // achar(13)
    ! The low bits describe the original spelling, independent of CPP selection.
    integer(c_int8_t), parameter :: code_token=0, space_gap=1, comment=2, directive=3, newline=4, &
        separator=5, continuation_mark=6, signature=7, opaque=8, empty_fragment=9, inactive_bit=16
    integer(c_int8_t), parameter :: sequence_field=10, initial_mark=11
    character(12), parameter :: kind_names(0:11) = [character(12) :: 'token', 'whitespace', &
        'comment', 'directive', 'newline', 'semicolon', 'continuation', 'bom', 'opaque', 'empty','sequence','initial']
    character(*), parameter :: bom = char(239)//char(187)//char(191)
contains
    pure logical function fixed_form(path,form)
        character(*), intent(in) :: path
        character(*), optional, intent(in) :: form
        integer :: dot
        if (present(form)) then
            if (form/='auto') then
                fixed_form=form=='fixed'
                return
            end if
        end if
        fixed_form=.false.
        dot=index(path,'.',back=.true.)
        if (dot==0) return
        select case(lower(path(dot+1:)))
        case('f','for','ftn','f77')
            fixed_form=.true.
        end select
    end function
    ! Hash already-normalized strings. As with Fortran equality, trailing
    ! blanks do not participate. Callers check exact keys after hashing.
    pure integer function bucket(name,capacity) result(i)
        character(*), intent(in) :: name
        integer, intent(in) :: capacity
        integer :: h,j
        h=0
        do j=1,len_trim(name)
            h=ieor(ishftc(h,5),iachar(name(j:j)))
        end do
        h=ieor(h,shiftr(h,16))
        h=ieor(h,ishftc(h,9))
        i=modulo(h,capacity)+1
    end function

    ! Fortran identifiers are ASCII. Do not fold punctuation or UTF-8 bytes.
    pure integer function folded_code(ch) result(folded)
        character, intent(in) :: ch
        folded = iachar(ch)
        if (folded >= iachar('A') .and. folded <= iachar('Z')) folded = folded+32
    end function

    pure function lower(value) result(folded)
        character(*), intent(in) :: value
        character(len(value)) :: folded
        integer :: j
        do j=1,len(value)
            folded(j:j)=achar(folded_code(value(j:j)))
        end do
    end function

    ! Compare a zero-based, half-open source span with an already folded key.
    pure logical function matches_key(text,a,b,key) result(equal)
        character, intent(in) :: text(:)
        integer, intent(in) :: a,b
        character(*), intent(in) :: key
        integer :: j
        equal = .false.
        if (b-a /= len(key)) return
        do j = 1,len(key)
            if (folded_code(text(a+j)) /= iachar(key(j:j))) return
        end do
        equal = .true.
    end function

    pure subroutine fold_span(text,a,b,dest)
        character, intent(in) :: text(:)
        integer, intent(in) :: a,b
        character(*), intent(out) :: dest
        integer :: j
        if (b-a < len(dest)) dest(b-a+1:) = ' '
        do j = 1,b-a
            dest(j:j) = achar(folded_code(text(a+j)))
        end do
    end subroutine

    ! Pass the populated slices only. Gap i is both the tail of token i and
    ! the head of token i+1. Gap 0 precedes the first token; with no tokens
    ! it is the whole source. The returned Fortran slice may be empty.
    pure subroutine liminal_range(ends, hi, gap, first, last)
        integer, intent(in) :: ends(:), hi(:), gap
        integer, intent(out) :: first, last

        first = 1
        last = size(ends)
        if (gap > 0) first = locate(hi(gap))+1
        if (gap < size(hi)) last = locate(hi(gap+1))-1
    contains
        pure integer function locate(offset) result(left)
            integer, intent(in) :: offset
            integer :: right, mid
            left = 1
            right = size(ends)+1
            do while (left < right)
                mid = left+(right-left)/2
                if (ends(mid) < offset) then
                    left = mid+1
                else
                    right = mid
                end if
            end do
        end function
    end subroutine

    ! Single-file entry point for documentation workers. The caller provides
    ! space for 2*n+1 offsets, including empty continued string fragments.
    integer(c_int) function scan_source(n, text, ends) bind(c)
        integer(c_int), value :: n
        character(kind=c_char), intent(in) :: text(n)
        integer(c_int), intent(out) :: ends(2*n+1)
        scan_source = scan_file(text, ends)
    end function

    integer(c_int) function find_names(n, hashes, key, hits) bind(c)
        integer(c_int), value :: n, key
        integer(c_int), intent(in) :: hashes(n)
        integer(c_int), intent(out) :: hits(n)
        integer :: i
        find_names = 0
        do i = 1, n
            if (hashes(i) /= key) cycle
            find_names = find_names+1
            hits(find_names) = i-1
        end do
    end function

    ! Pack source tokens into parallel arrays. Keep separate physical fragments
    ! of continued tokens: their intervening comments belong to the source.
    subroutine index_files(n, buffers, sizes, starts, stops, statements, hashes, events, declarations, &
                           masks, boundaries, categories, counts) bind(c)
        integer(c_int), value :: n
        type(c_ptr), intent(in) :: buffers(n), starts(n), stops(n), statements(n), hashes(n), events(n)
        type(c_ptr), intent(in) :: declarations(n)
        type(c_ptr), intent(in) :: masks(n), boundaries(n), categories(n)
        integer(c_int), intent(in) :: sizes(n)
        integer(c_int), intent(out) :: counts(4,n)
        character(kind=c_char), pointer, contiguous :: text(:), mask(:)
        integer(c_int), pointer, contiguous :: lo(:), hi(:), stmt(:), hash(:), event(:)
        integer(c_int), pointer, contiguous :: candidate(:), ends(:)
        integer(c_int8_t), pointer, contiguous :: kinds(:)
        integer :: k, m

        !$omp parallel do schedule(dynamic) private(text, lo, hi, stmt, hash, event, candidate, m, mask, ends, kinds)
        do k = 1, n
            m = sizes(k)
            call c_f_pointer(buffers(k), text, [m])
            call c_f_pointer(starts(k), lo, [m])
            call c_f_pointer(stops(k), hi, [m])
            call c_f_pointer(statements(k), stmt, [m+1])
            call c_f_pointer(hashes(k), hash, [m])
            call c_f_pointer(events(k), event, [m])
            call c_f_pointer(declarations(k), candidate, [m])
            call c_f_pointer(boundaries(k), ends, [2*m+1])
            call c_f_pointer(categories(k), kinds, [2*m+1])
            ! Omit absent masks explicitly: ifx can report a null C mask as PRESENT.
            if (c_associated(masks(k))) then
                call c_f_pointer(masks(k), mask, [m])
                call index_source(text, lo, hi, stmt, hash, event, candidate, ends, kinds, counts(:,k), mask)
            else
                call index_source(text, lo, hi, stmt, hash, event, candidate, ends, kinds, counts(:,k))
            end if
        end do
        !$omp end parallel do
    end subroutine

    subroutine index_source(text, lo, hi, stmt, hash, event, candidate, ends, kinds, counts, mask)
        character(kind=c_char), contiguous, intent(in) :: text(:)
        integer, contiguous, intent(out) :: lo(:), hi(:), stmt(:), hash(:), event(:), candidate(:)
        integer, contiguous, intent(out) :: ends(:)
        integer(c_int8_t), contiguous, intent(out) :: kinds(:)
        integer, intent(out) :: counts(4)
        character(kind=c_char), optional, intent(in) :: mask(:)
        integer :: nr

        nr = scan_file(text, ends, .true., mask, kinds)
        if (nr < 0) then
            counts = nr
            return
        end if
        call index_lexemes(text,lo,hi,stmt,hash,event,candidate,ends(:nr),kinds(:nr),counts)
    end subroutine

    ! Consumers may inspect the original fragment boundaries before assembly.
    subroutine index_lexemes(text,lo,hi,stmt,hash,event,candidate,ends,kinds,counts,continued,unmarked)
        character(kind=c_char), intent(in) :: text(:)
        integer, intent(out) :: lo(:),hi(:),stmt(:),hash(:),event(:),candidate(:),counts(4)
        integer, intent(inout) :: ends(:)
        integer(c_int8_t), intent(inout) :: kinds(:)
        logical, optional, intent(out) :: continued
        logical(c_bool), allocatable, optional, intent(out) :: unmarked(:)
        counts(4) = size(ends)
        call assemble(text, ends, kinds, lo, hi, stmt, hash, counts(:2),continued,unmarked)
        call outline(text, lo, hi, stmt(:counts(2)+1), event, candidate, counts(3))
    end subroutine

    ! Emit opening keyword indices and negated closing statement numbers.
    ! Only explicit program units; interface bodies also have their own scope.
    subroutine outline(text, lo, hi, stmt, event, candidate, ne)
        character(kind=c_char), intent(in) :: text(:)
        integer, intent(in) :: lo(:), hi(:), stmt(:)
        integer, intent(out) :: event(:), candidate(:), ne
        integer :: s, first, last, j, depth, interfaces
        ne = 0
        interfaces = 0
        do s = 1, size(stmt)-1
            first = stmt(s)+1
            last = stmt(s+1)
            candidate(s) = 0
            if (first > last) cycle
            if (text(lo(first)+1) >= '0' .and. text(lo(first)+1) <= '9') first = first+1
            if (first > last) cycle
            if (word(first,'integer') .or. word(first,'real') .or. word(first,'complex') .or. &
                word(first,'double') .or. word(first,'doubleprecision') .or. word(first,'doublecomplex') .or. &
                word(first,'byte') .or. word(first,'typeof') .or. word(first,'classof') .or. &
                word(first,'logical') .or. word(first,'character') .or. &
                word(first,'type') .or. word(first,'class') .or. word(first,'procedure')) candidate(s) = 1
            if (word(first,'interface').or.word(first,'abstract')) then
                if (first==last) then
                    interfaces=interfaces+1
                else if (word(first,'abstract')) then
                    if (word(first+1,'interface')) interfaces=interfaces+1
                else if (.not.word(first+1,'=').and..not.word(first+1,'=>').and..not.word(first+1,'%') &
                         .and..not.word(first+1,'(')) then
                    interfaces=interfaces+1
                end if
                cycle
            end if
            if (word(first,'endinterface')) then
                if (first<last) then
                    if (.not.name_start(first+1)) cycle
                end if
                interfaces=max(0,interfaces-1)
                cycle
            end if
            if (word(first,'end')) then
                if (first < last) then
                    if (word(first+1,'interface')) interfaces=max(0,interfaces-1)
                    if (.not.unit_keyword(first+1).and..not.word(first+1,'submodule').and. &
                        .not.word(first+1,'procedure')) cycle
                end if
                ne = ne+1
                event(ne) = -s
                cycle
            end if
            if (word(first,'endsubroutine') .or. word(first,'endfunction') .or. &
                word(first,'endmodule') .or. word(first,'endprogram').or. &
                word(first,'endsubmodule').or.word(first,'endprocedure')) then
                if (last>first+1.or..not.name_start(last)) cycle
                ne = ne+1
                event(ne) = -s
                cycle
            end if
            ! SUBMODULE (ancestor[:parent]) child. Keep the event on the
            ! keyword, as for other units, despite the intervening parent id.
            if (word(first,'submodule').and.(last-first==4.or.last-first==6)) then
                if (last-first==6.and..not.word(first+3,':')) cycle
                if (word(first+1,'(').and.word(last-1,')').and.name_start(last)) then
                    ne=ne+1
                    event(ne)=first
                    cycle
                end if
            end if
            depth = 0
            do j = first, last-1
                if (word(j,'(')) depth = depth+1
                if (word(j,')')) depth = depth-1
                if (depth /= 0) cycle
                if (word(j,'=') .or. word(j,'::') .or. word(j,'%') .or. word(j,',')) exit
                if (.not. unit_keyword(j)) cycle
                ! A module statement has exactly two tokens. MODULE may
                ! otherwise occur anywhere in a procedure's prefix list.
                if (word(j,'module').and.(j/=first.or.last/=first+1)) then
                    if (.not.word(j+1,'procedure')) cycle
                    ! In a generic interface this is a list of specifics,
                    ! not the start of a separate procedure implementation.
                    if (interfaces>0.or.j/=first.or.last/=j+2.or..not.name_start(last)) exit
                    ne=ne+1
                    event(ne)=j+1
                    exit
                end if
                if (name_start(j+1)) then
                    ne = ne+1
                    event(ne) = j
                end if
                exit
            end do
        end do
    contains
        logical function name_start(k)
            integer, intent(in) :: k
            select case (text(lo(k)+1))
            case ('a':'z','A':'Z','_')
                name_start=.true.
            case default
                name_start=.false.
            end select
        end function

        logical function unit_keyword(k)
            integer, intent(in) :: k
            unit_keyword = word(k,'subroutine') .or. word(k,'function') .or. &
                           word(k,'module') .or. word(k,'program')
        end function

        logical function word(k, target)
            integer, intent(in) :: k
            character(*), intent(in) :: target
            integer :: p, code
            word = .false.
            if (hi(k)-lo(k) /= len(target)) return
            do p = 1, len(target)
                code = iachar(text(lo(k)+p))
                if (code >= 65 .and. code <= 90) code = code+32
                if (code /= iachar(target(p:p))) return
            end do
            word = .true.
        end function
    end subroutine

    subroutine assemble(text, raw, kinds, lo, hi, stmt, hash, counts,continued,unmarked)
        character(kind=c_char), intent(in) :: text(:)
        integer, intent(inout) :: raw(:)
        integer(c_int8_t), intent(inout) :: kinds(:)
        integer, intent(out) :: lo(:), hi(:), stmt(:), hash(:), counts(2)
        logical, optional, intent(out) :: continued
        logical(c_bool), allocatable, optional, intent(out) :: unmarked(:)
        integer :: i, j, a, b, nt, ns, code, h
        logical :: continuation, leading, new_statement, fragment

        nt = 0
        ns = 0
        b = 0
        continuation = .false.
        leading = .true.
        new_statement = .true.
        if (present(continued)) continued=.false.
        do i = 1, size(raw)
            a = b+1
            fragment = raw(i) < 0
            b = abs(raw(i))
            raw(i) = b
            if (b < a) then
                kinds(i) = kinds(i)+empty_fragment
                cycle
            end if
            if (.not. fragment .and. kinds(i) /= inactive_bit+opaque .and. kinds(i) /= directive) then
                select case (text(a))
                case (' ', achar(9), achar(11), achar(12))
                    kinds(i) = kinds(i)+space_gap
                case ('!')
                    kinds(i) = kinds(i)+comment
                case ('#')
                    kinds(i) = kinds(i)+directive
                case (achar(10),achar(13))
                    kinds(i) = kinds(i)+newline
                case (';')
                    kinds(i) = kinds(i)+separator
                case ('&')
                    kinds(i) = kinds(i)+continuation_mark
                end select
            end if
            select case (kinds(i))
            case (newline)
                if (.not. continuation) new_statement = .true.
                leading = .true.
                cycle
            case (separator)
                new_statement = .true.
                continuation = .false.
                cycle
            case (continuation_mark)
                if (leading.and.continuation.and.nt>0.and.present(continued)) then
                    if (text(hi(nt)+1)=='&') continued=.true.
                end if
                continuation = .not. leading
                leading = .false.
                cycle
            case (code_token)
                ! Only active tokens enter the semantic index.
                ! GNU Fortran also accepts a missing leading ampersand
                ! inside a continued literal. Only the scanner knows
                ! which apparent words are actually string fragments.
                if (fragment.and.continuation.and.present(unmarked)) then
                    if (.not.allocated(unmarked)) allocate(unmarked(size(text)),source=.false._c_bool)
                    unmarked(a)=.true.
                    if (present(continued)) continued=.true.
                end if
            case default
                cycle
            end select
            leading = .false.
            continuation = .false.
            if (new_statement) then
                ns = ns+1
                stmt(ns) = nt
                new_statement = .false.
            end if
            nt = nt+1
            lo(nt) = a-1
            hi(nt) = b
            ! Filter name lookups cheaply. Python confirms exact spelling.
            h = 0
            if (.not. fragment) then
                select case (text(a))
                case ('a':'z','A':'Z','_')
                    do j = a, b
                        code = iachar(text(j))
                        if (code >= 65 .and. code <= 90) code = code+32
                        h = ieor(ishftc(h, 5), code)
                    end do
                    if (h == 0) h = 1  ! Zero is reserved for non-names.
                end select
            end if
            hash(nt) = h
        end do
        stmt(ns+1) = nt
        counts = [nt, ns]
    end subroutine

    subroutine scan_files(n, buffers, sizes, outputs, counts) bind(c)
        integer(c_int), value :: n
        type(c_ptr), intent(in) :: buffers(n), outputs(n)
        integer(c_int), intent(in) :: sizes(n)
        integer(c_int), intent(out) :: counts(n)
        character(kind=c_char), pointer, contiguous :: text(:)
        integer(c_int), pointer, contiguous :: ends(:)
        integer :: k

        !$omp parallel do schedule(dynamic) private(text, ends)
        do k = 1, n
            call c_f_pointer(buffers(k), text, [sizes(k)])
            ! A continued literal may include an empty string fragment.
            call c_f_pointer(outputs(k), ends, [2*sizes(k)+1])
            counts(k) = scan_file(text, ends)
        end do
        !$omp end parallel do
    end subroutine

    function scan_file(text, ends, mark_fragments, mask, kinds) result(count)
        character(kind=c_char), contiguous, intent(in) :: text(:)
        integer(c_int), contiguous, intent(out) :: ends(:)
        logical, optional, intent(in) :: mark_fragments
        character(kind=c_char), optional, intent(in) :: mask(:)
        integer(c_int8_t), optional, intent(out) :: kinds(:)
        logical :: fragment, inactive, eol, failed, continued_directive
        integer :: count, first, last, i, j, state, delim, ch, left, physical_end
        integer :: before, active_delim, skipped_delim

        count = 0
        continued_directive = .false.
        fragment = .false.
        active_delim = 0
        skipped_delim = 0
        first = 1
        if (size(text) >= 3) then
            if (transfer(text(:3),bom) == bom) then
                count = 1
                ends(1) = 3
                if (present(kinds)) kinds(1) = signature
                first = 4
            end if
        end if
        do while (first <= size(text))
            before = count
            inactive = .false.
            if (present(mask)) inactive = mask(first) /= achar(0)
            delim = merge(skipped_delim,active_delim,inactive)
            failed = .false.
            last = first
            do while (last < size(text))
                if (text(last) == achar(10) .or. text(last) == achar(13)) exit
                last = last + 1
            end do
            physical_end = last
            eol = text(last) == achar(10) .or. text(last) == achar(13)
            if (text(last) == achar(13) .and. last < size(text)) then
                if (text(last+1) == achar(10)) physical_end = last+1
            end if
            left = first
            ! A backslash-spliced directive owns its following physical
            ! lines even in a raw index. Keep each original newline separate.
            if (continued_directive) then
                j = merge(last-1,last,eol)
                continued_directive = .false.
                if (j >= first) then
                    continued_directive = text(j) == achar(92)
                    call emit(j)
                    if (present(kinds)) kinds(count) = directive
                end if
                if (eol) then
                    call emit(physical_end)
                    if (present(kinds)) kinds(count) = code_token
                end if
                first = physical_end+1
                cycle
            end if
            state = s_start
            if (delim /= 0) then
                do while (left <= last)
                    if (text(left) == achar(13) .or. index(blank, text(left)) == 0) exit
                    left = left + 1
                end do
                if (left > first) call emit(left-1)
                if (left <= last) then
                    if (text(left) /= '!' .and. text(left) /= '#' .and. .not. (left == last .and. eol)) then
                        state = delim
                        delim = 0
                        if (text(left) == '&') call emit(left)
                        fragment = present(mark_fragments)
                    end if
                end if
            end if
            do i = left, last
                ch = iachar(text(i))
                if (ch == 13) ch = 10
                if (ch >= 128) then
                    select case (state)
                    case (s_str_a, s_str_a_lc)
                        state = s_str_a
                    case (s_str_q, s_str_q_lc)
                        state = s_str_q
                    case default
                        failed = .true.
                        exit
                    end select
                    cycle
                end if
                state = transit(ch, state)
                if (state == s_end) then
                    call emit(i-1)
                    state = transit(ch, s_start)
                end if
                if (state == s_cmt) then
                    if (eol .and. text(left) == '#') continued_directive = text(last-1) == achar(92)
                    if (eol) call emit(last-1)
                    exit
                end if
                if (state > 0) cycle
                select case (state)
                case (s_op_def_slash)
                    j = i+1
                    do while (j <= last)
                        if (index(blank, text(j)) == 0) exit
                        j = j+1
                    end do
                    state = s_op
                    if (j <= last) then
                        if (text(j) == ')') then
                            call emit(i-1)
                        else if (index('=/', text(i+1)) /= 0) then
                            call emit(i-1)
                            state = s_op_slash
                        end if
                    end if
                case (s_str_a_lc_end, s_str_q_lc_end)
                    j = i-1
                    do while (text(j) /= '&')
                        j = j-1
                    end do
                    call emit(j-1)
                    call emit(j)
                    if (j < i-1) call emit(i-1)
                    delim = merge(s_str_a, s_str_q, state == s_str_a_lc_end)
                case (s_num_op_kw_end, s_num_exponent_word)
                    j = i-1
                    do while (j >= left)
                        if (text(j) == '.') exit
                        j = j-1
                    end do
                    if (state == s_num_op_kw_end) then
                        call emit(j-1)
                        state = s_op
                    else if (j < left) then
                        call emit(i-2)
                        state = merge(s_id_kind, s_id, text(i) == '_')
                    else
                        state = s_num_op_kw
                    end if
                case default
                    ! A physical fragment of a dotted operator can look
                    ! incomplete on either side of a continuation. Defer
                    ! its token boundary to the logical statement scan.
                    if (i>left) then
                        if (any(text(left:i-1)=='.')) then
                            j=first
                            do while(j<left)
                                if (index(blank,text(j))==0) exit
                                j=j+1
                            end do
                            if (text(i)=='&'.or.text(j)=='&') then
                                call emit(i-1)
                                state=transit(ch,s_start)
                                if (state==s_cmt) then
                                    if (eol) call emit(last-1)
                                    exit
                                end if
                                if (state>0) cycle
                            end if
                        end if
                    end if
                    failed = .true.
                    exit
                end select
            end do
            if (failed) then
                if (.not. inactive) then
                    count = -i
                    return
                end if
                ! Disabled branches need not contain valid Fortran.
                count = before
                fragment = .false.
                call emit(merge(last-1,last,eol))
                kinds(count) = inactive_bit+opaque
                if (eol) then
                    call emit(physical_end)
                    kinds(count) = inactive_bit
                end if
                delim = 0
            else
                if (left <= last) call emit(physical_end)
                if (present(kinds)) kinds(before+1:count) = merge(inactive_bit,code_token,inactive)
            end if
            if (inactive) then
                skipped_delim = delim
            else
                active_delim = delim
                skipped_delim = 0
            end if
            first = physical_end+1
        end do
    contains
        subroutine emit(pos)
            integer, value :: pos
            count = count+1
            ends(count) = pos
            if (fragment) ends(count) = -pos
            fragment = .false.
            left = pos+1
        end subroutine
    end function
end module
