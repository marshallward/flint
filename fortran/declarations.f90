! Structural declarations. Spans are inclusive indices into the caller's
! physical token arrays. Zero means absent. Expressions remain opaque.
module declarations
    use paths, only: lower
    use bulk_scanner, only: matches_key, fold_span
    use preprocessing, only: macro_history
    implicit none
    private
    public :: span, entity, declaration, parse_declaration, spelling, group_end, keyword_length
    integer, parameter :: keyword_length = 16

    type span
        integer :: first=0, last=0
    end type
    type entity
        type(span) :: tokens, initialization
    end type
    type declaration
        type(span) :: spec
        type(span), allocatable :: attributes(:)
        type(entity), allocatable :: entities(:)
    end type
contains
    function spelling(text,lo,hi,t) result(word)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),t
        character(keyword_length) :: word
        ! A longer name cannot be a keyword. Never compare a truncated prefix.
        word = ''
        if (hi(t)-lo(t) <= len(word)) call fold_span(text,lo(t),hi(t),word)
    end function

    ! Match nested groups, including legacy array constructors. Return zero
    ! for an unmatched opener or a mismatched closer.
    integer function group_end(text,lo,hi,first,last) result(finish)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),first,last
        character(2) :: stack(last-first+1)
        integer :: t,depth
        finish = 0
        depth = 0
        do t = first,last
            if (hi(t)-lo(t) > 2) cycle
            select case(spelling(text,lo,hi,t))
            case ('(')
                depth = depth+1
                stack(depth) = ')'
            case ('[')
                depth = depth+1
                stack(depth) = ']'
            case ('(/')
                depth = depth+1
                stack(depth) = '/)'
            case (')',']','/)')
                if (depth == 0) return
                if (stack(depth) /= spelling(text,lo,hi,t)) return
                depth = depth-1
                if (depth == 0) then
                    finish = t
                    return
                end if
            end select
        end do
    end function

    subroutine parse_declaration(text,lo,hi,hash,first,last,decl,history)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),first,last
        type(declaration), intent(out) :: decl
        type(macro_history), intent(in) :: history
        character(:), allocatable :: value
        type(span) :: attrs(last-first+1)
        type(entity) :: objects(last-first+1)
        integer :: p,start,spec_end,na,ne,init
        logical :: proc,separator,pointer_attr

        p = first
        proc = at('procedure')
        if (proc) then
            p = p+1
            if (.not. at('(')) return
            p = p+1
            if (.not. at(')')) then
                if (p > last) return
                if (hash(p) == 0) return
                start = p
                if (.not. type_spec()) p = start+1
            end if
            if (.not. at(')')) return
            p = p+1
        else
            if (.not. type_spec()) return
        end if
        spec_end = p-1
        na = 0
        pointer_attr = .false.
        do while (p <= last)
            ! A configuration header can supply a whole optional attribute.
            ! Keep its invocation as the source span, never synthetic bytes.
            if (hash(p) /= 0 .and. history%used > 0) then
                call history%replacement(lo(p),transfer(text(lo(p)+1:hi(p)),repeat(' ',hi(p)-lo(p))),value)
                if (len(value) == 0) then
                    p = p+1
                    cycle
                end if
                if (value(:1) == ',') then
                    value = lower(trim(adjustl(value(2:))))
                    select case(value)
                    case ('pointer','private','public','optional','protected','save')
                        if (value == 'pointer') pointer_attr = .true.
                    case ('allocatable','asynchronous','contiguous','external','intrinsic','parameter','target','value','volatile')
                        if (proc) return
                    case default
                        return
                    end select
                    na = na+1
                    attrs(na) = span(p,p)
                    p = p+1
                    cycle
                end if
            end if
            if (.not. at(',')) exit
            p = p+1
            if (p > last) return
            start = p
            select case(spelling(text,lo,hi,p))
            case ('pointer','private','public','optional','protected','save')
                if (at('pointer')) pointer_attr = .true.
                p = p+1
            case ('allocatable','asynchronous','contiguous','external','intrinsic','parameter','target','value','volatile')
                if (proc) return
                p = p+1
            case ('dimension','intent','bind','rank','codimension')
                if (proc .and. .not. (at('intent') .or. at('bind'))) return
                p = p+1
                if (spelling(text,lo,hi,start) == 'codimension') then
                    if (.not. at('[')) return
                else
                    if (.not. at('(')) return
                end if
                if (.not. consume_group()) return
            case ('pass','nopass')
                if (.not. proc) return
                p = p+1
                if (at('(')) then
                    if (spelling(text,lo,hi,start) == 'nopass') return
                    if (.not. consume_group()) return
                end if
            case default
                return
            end select
            na = na+1
            attrs(na) = span(start,p-1)
        end do
        separator = at('::')
        if (na > 0 .and. .not. separator) return
        if (separator) p = p+1
        ne = 0
        do
            if (p > last) return
            if (hash(p) == 0) return
            start = p
            p = p+1
            if (.not. proc) then
                if (at('(')) then
                    if (.not. consume_group()) return
                end if
                if (at('[')) then
                    if (.not. consume_group()) return
                end if
                if (at('*')) then
                    if (.not. char_length()) return
                end if
            end if
            ne = ne+1
            if (at('=') .or. at('=>')) then
                if (.not. separator) return
                if (proc .and. (.not. pointer_attr .or. at('='))) return
                init = p
                p = p+1
                do while (p <= last)
                    select case(spelling(text,lo,hi,p))
                    case (',')
                        exit
                    case ('(','[','(/')
                        p = group_end(text,lo,hi,p,last)+1
                        if (p == 1) return
                    case (')',']','/)')
                        return
                    case default
                        p = p+1
                    end select
                end do
                if (p == init+1) return
                objects(ne)%initialization = span(init,p-1)
            end if
            objects(ne)%tokens = span(start,p-1)
            if (p > last) exit
            if (.not. at(',')) return
            p = p+1
        end do
        ! Publish only complete matches, never a partial declaration.
        decl%spec = span(first,spec_end)
        decl%attributes = attrs(:na)
        decl%entities = objects(:ne)
    contains
        logical function at(literal)
            character(*), intent(in) :: literal
            at = p <= last
            if (at) at = matches_key(text,lo(p),hi(p),literal)
        end function

        logical function consume_group() result(ok)
            integer :: finish
            finish = group_end(text,lo,hi,p,last)
            ok = finish > p+1
            if (ok) p = finish+1
        end function

        logical function char_length() result(ok)
            p = p+1
            ok = p <= last
            if (.not. ok) return
            if (at('(')) then
                ok = consume_group()
            else
                ok = all(text(lo(p)+1:hi(p)) >= '0' .and. text(lo(p)+1:hi(p)) <= '9')
                if (ok) p = p+1
            end if
        end function

        logical function type_spec() result(ok)
            ok = .false.
            select case(spelling(text,lo,hi,p))
            case ('double')
                p = p+1
                if (.not. at('precision')) return
                p = p+1
            case ('type','class')
                p = p+1
                if (.not. at('(')) return
                if (.not. consume_group()) return
            case ('integer','real','logical','complex','character')
                p = p+1
                if (at('(')) then
                    if (.not. consume_group()) return
                else if (at('*') .and. spelling(text,lo,hi,p-1) == 'character') then
                    if (.not. char_length()) return
                end if
            case default
                return
            end select
            ok = .true.
        end function
    end subroutine
end module
