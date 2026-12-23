! Structural declarations. Spans are inclusive indices into the caller's
! semantic token arrays. Zero means absent. Expressions remain opaque.
module declarations
    use iso_c_binding, only: c_bool
    use bulk_scanner, only: matches_key, fold_span
    implicit none
    private
    public :: span, entity, declaration, parse_declaration, declared_names, spelling, group_end, keyword_length
    integer, parameter :: keyword_length = 16

    type span
        integer :: first=0, last=0
    end type
    type entity
        type(span) :: tokens, initialization
    end type
    type declaration
        type(span) :: spec
        logical(c_bool) :: is_procedure=.false., is_parameter=.false., is_pointer=.false.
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

    subroutine parse_declaration(text,lo,hi,hash,first,last,decl)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),first,last
        type(declaration), intent(out) :: decl
        integer :: count
        logical :: callable
        call scan_declaration(text,lo,hi,hash,first,last,count,callable,decl=decl)
    end subroutine

    ! The same grammar without materializing the span arrays. Supply space
    ! for up to last-first+1 token indices. Only the first count entries
    ! are valid; a failed match always returns count zero.
    subroutine declared_names(text,lo,hi,hash,first,last,names,count,callable)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),first,last
        integer, intent(out) :: names(:),count
        logical, intent(out) :: callable
        call scan_declaration(text,lo,hi,hash,first,last,count,callable,names=names)
    end subroutine

    subroutine scan_declaration(text,lo,hi,hash,first,last,count,callable,decl,names)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),first,last
        integer, intent(out) :: count
        logical, intent(out) :: callable
        type(declaration), optional, intent(out) :: decl
        integer, optional, intent(out) :: names(:)
        type(span), allocatable :: attrs(:)
        type(entity), allocatable :: objects(:)
        integer :: p,start,spec_end,na,ne,init
        logical :: proc,separator,pointer_attr,parameter_attr

        count=0
        p = first
        proc = at('procedure')
        callable = proc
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
        ! The old CHARACTER*len form permits a comma before the
        ! entity list. With :: the comma introduces attributes.
        if (at(',').and.spec_end>=first+2) then
            if (spelling(text,lo,hi,first)=='character'.and.spelling(text,lo,hi,first+1)=='*') then
                do start=p+1,last
                    if (spelling(text,lo,hi,start)=='::') exit
                end do
                if (start>last) p=p+1
            end if
        end if
        if (present(decl)) allocate(attrs(last-first+1),objects(last-first+1))
        na = 0
        pointer_attr = .false.
        parameter_attr = .false.
        do while (at(','))
            p = p+1
            if (p > last) return
            start = p
            select case(spelling(text,lo,hi,p))
            case ('pointer','private','public','optional','protected','save')
                if (at('pointer')) pointer_attr = .true.
                p = p+1
            case ('external','intrinsic')
                if (proc) return
                callable = .true.
                p = p+1
            case ('allocatable','asynchronous','contiguous','parameter','target','value','volatile')
                if (proc) return
                if (at('parameter')) parameter_attr = .true.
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
            if (present(decl)) attrs(na) = span(start,p-1)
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
                if (present(decl)) objects(ne)%initialization = span(init,p-1)
            end if
            if (present(decl)) objects(ne)%tokens = span(start,p-1)
            if (present(names)) names(ne)=start
            if (p > last) exit
            if (.not. at(',')) return
            p = p+1
        end do
        ! Publish only complete matches, never a partial declaration.
        count=ne
        if (present(decl)) then
            decl%spec = span(first,spec_end)
            decl%is_procedure = callable
            decl%is_parameter = parameter_attr
            decl%is_pointer = pointer_attr
            decl%attributes = attrs(:na)
            decl%entities = objects(:ne)
        end if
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
            case ('doubleprecision','doublecomplex','byte')
                p = p+1
            case ('type','class','typeof','classof')
                p = p+1
                if (.not. at('(')) return
                if (.not. consume_group()) return
            case ('integer','real','logical','complex','character')
                p = p+1
                if (at('(')) then
                    if (.not. consume_group()) return
                else if (at('*')) then
                    ! Numeric *size is a storage extension, not a KIND selector.
                    if (spelling(text,lo,hi,p-1)/='character') then
                        if (p==last) return
                        if (hash(p+1)/=0.or.spelling(text,lo,hi,p+1)=='(') return
                    end if
                    if (.not. char_length()) return
                end if
            case default
                return
            end select
            ok = .true.
        end function
    end subroutine
end module
