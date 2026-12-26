! Structural declarations. Spans are inclusive indices into the caller's
! semantic token arrays. Zero means absent. Expressions remain opaque.
module declarations
    use iso_c_binding, only: c_bool
    use bulk_scanner, only: matches_key, fold_span, folded_code
    implicit none
    private
    public :: span, entity, declaration, parse_declaration, declared_names, spelling, group_end, keyword_length
    public :: attribute_spec, attribute_kind, same_name
    integer, parameter :: keyword_length = 16

    integer, parameter, public :: attr_unknown = 0, attr_pointer = 1, attr_private = 2, attr_public = 3, &
        attr_optional = 4, attr_protected = 5, attr_save = 6, attr_external = 7, attr_intrinsic = 8, &
        attr_allocatable = 9, attr_asynchronous = 10, attr_contiguous = 11, attr_parameter = 12, &
        attr_target = 13, attr_value = 14, attr_volatile = 15, attr_dimension = 16, attr_intent = 17, &
        attr_bind = 18, attr_rank = 19, attr_codimension = 20, attr_pass = 21, attr_nopass = 22, &
        attr_abstract = 23, attr_extends = 24, attr_deferred = 25, attr_non_overridable = 26

    type span
        integer :: first = 0, last = 0
    end type
    type, extends(span) :: attribute_spec
        integer :: kind = attr_unknown
    end type
    type entity
        type(span) :: tokens, initialization
        ! R803 fixes the order name, array, coarray, length, initialization.
        ! Only two extra endpoints are needed to recover all three suffixes.
        integer, private :: shape_end = 0, coshape_end = 0
    contains
        procedure :: shape => entity_shape
        procedure :: coshape => entity_coshape
        procedure :: length_spec
    end type
    type declaration
        type(span) :: spec
        logical(c_bool) :: is_procedure = .false., is_parameter = .false., is_pointer = .false.
        type(attribute_spec), allocatable :: attributes(:)
        type(entity), allocatable :: entities(:)
    contains
        procedure :: has => has_attribute
        procedure :: shape => declaration_shape
        procedure :: coshape => declaration_coshape
    end type
contains
    pure integer function attribute_kind(word) result(kind)
        character(*), intent(in) :: word

        select case (word)
        case ('pointer')
            kind = attr_pointer
        case ('private')
            kind = attr_private
        case ('public')
            kind = attr_public
        case ('optional')
            kind = attr_optional
        case ('protected')
            kind = attr_protected
        case ('save')
            kind = attr_save
        case ('external')
            kind = attr_external
        case ('intrinsic')
            kind = attr_intrinsic
        case ('allocatable')
            kind = attr_allocatable
        case ('asynchronous')
            kind = attr_asynchronous
        case ('contiguous')
            kind = attr_contiguous
        case ('parameter')
            kind = attr_parameter
        case ('target')
            kind = attr_target
        case ('value')
            kind = attr_value
        case ('volatile')
            kind = attr_volatile
        case ('dimension')
            kind = attr_dimension
        case ('intent')
            kind = attr_intent
        case ('bind')
            kind = attr_bind
        case ('rank')
            kind = attr_rank
        case ('codimension')
            kind = attr_codimension
        case ('pass')
            kind = attr_pass
        case ('nopass')
            kind = attr_nopass
        case ('abstract')
            kind = attr_abstract
        case ('extends')
            kind = attr_extends
        case ('deferred')
            kind = attr_deferred
        case ('non_overridable')
            kind = attr_non_overridable
        case default
            kind = attr_unknown
        end select
    end function attribute_kind

    pure function entity_shape(self) result(tokens)
        class(entity), intent(in) :: self
        type(span) :: tokens
        if (self%shape_end /= 0) tokens = span(self%tokens%first + 1, self%shape_end)
    end function entity_shape

    pure function entity_coshape(self) result(tokens)
        class(entity), intent(in) :: self
        type(span) :: tokens
        if (self%coshape_end /= 0) tokens = span(max(self%tokens%first, self%shape_end) + 1, self%coshape_end)
    end function entity_coshape

    ! Exclude the leading star, retaining any parentheses around the length.
    pure function length_spec(self) result(tokens)
        class(entity), intent(in) :: self
        type(span) :: tokens
        integer :: first, last
        first = max(self%tokens%first, self%shape_end, self%coshape_end) + 2
        last = self%tokens%last
        if (self%initialization%first /= 0) last = self%initialization%first - 1
        if (first <= last) tokens = span(first, last)
    end function length_spec

    pure logical function has_attribute(self, kind) result(found)
        class(declaration), intent(in) :: self
        integer, intent(in) :: kind
        found = .false.
        if (allocated(self%attributes)) found = any(self%attributes%kind == kind)
    end function has_attribute

    ! Entity suffixes override shared attributes. Callers enumerating
    ! written expressions use the entity inquiries to avoid duplicates.
    function declaration_shape(self, k, rank_unknown) result(tokens)
        class(declaration), intent(in) :: self
        integer, intent(in) :: k
        logical, optional, intent(out) :: rank_unknown
        type(span) :: tokens
        integer :: i

        if (present(rank_unknown)) rank_unknown = .false.
        tokens = self%entities(k)%shape()
        if (tokens%first /= 0) return
        do i = 1, size(self%attributes)
            associate (attr => self%attributes(i))
                select case (attr%kind)
                case (attr_dimension)
                    tokens = span(attr%first + 1, attr%last)
                    if (present(rank_unknown)) rank_unknown = .false.
                case (attr_rank)
                    if (present(rank_unknown)) rank_unknown = .true.
                end select
            end associate
        end do
    end function declaration_shape

    pure function declaration_coshape(self, k) result(tokens)
        class(declaration), intent(in) :: self
        integer, intent(in) :: k
        type(span) :: tokens
        integer :: i

        tokens = self%entities(k)%coshape()
        if (tokens%first /= 0) return
        do i = 1, size(self%attributes)
            associate (attr => self%attributes(i))
                if (attr%kind /= attr_codimension) cycle
                tokens = span(attr%first + 1, attr%last)
                return
            end associate
        end do
    end function declaration_coshape

    ! Hashes reject mismatches cheaply; compare the full folded spelling on a hit.
    pure logical function same_name(text,lo,hi,hash,a,b) result(equal)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),a,b
        integer :: k
        equal=.false.
        if (hash(a)/=hash(b).or.hi(a)-lo(a)/=hi(b)-lo(b)) return
        do k=1,hi(a)-lo(a)
            if (folded_code(text(lo(a)+k))/=folded_code(text(lo(b)+k))) return
        end do
        equal=.true.
    end function

    function spelling(text,lo,hi,t) result(word)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),t
        character(keyword_length) :: word
        ! A longer name cannot be a keyword. Never compare a truncated prefix.
        word = ''
        if (hi(t) - lo(t) <= len(word)) call fold_span(text, lo(t), hi(t), word)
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
            if (hi(t) - lo(t) > 2) cycle
            select case(spelling(text, lo, hi, t))
            case ('(')
                depth = depth + 1
                stack(depth) = ')'
            case ('[')
                depth = depth + 1
                stack(depth) = ']'
            case ('(/')
                depth = depth + 1
                stack(depth) = '/)'
            case (')',']','/)')
                if (depth == 0) return
                if (stack(depth) /= spelling(text, lo, hi, t)) return
                depth = depth - 1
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
        call scan_declaration(text, lo, hi, hash, first, last, count, callable, decl=decl)
    end subroutine

    ! The same grammar without materializing the span arrays. Supply space
    ! for up to last-first+1 token indices. Only the first count entries
    ! are valid; a failed match always returns count zero.
    subroutine declared_names(text,lo,hi,hash,first,last,names,count,callable)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),first,last
        integer, intent(out) :: names(:),count
        logical, intent(out) :: callable
        call scan_declaration(text, lo, hi, hash, first, last, count, callable, names=names)
    end subroutine

    subroutine scan_declaration(text,lo,hi,hash,first,last,count,callable,decl,names)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),first,last
        integer, intent(out) :: count
        logical, intent(out) :: callable
        type(declaration), optional, intent(out) :: decl
        integer, optional, intent(out) :: names(:)
        type(attribute_spec), allocatable :: attrs(:)
        type(entity), allocatable :: objects(:)
        type(entity) :: object
        integer :: p, start, spec_end, na, ne
        logical :: proc,separator,pointer_attr,parameter_attr

        count = 0
        p = first
        proc = at('procedure')
        callable = proc
        if (proc) then
            p = p + 1
            if (.not. at('(')) return
            p = p + 1
            if (.not. at(')')) then
                if (p > last) return
                if (hash(p) == 0) return
                start = p
                if (.not. type_spec()) p = start + 1
            end if
            if (.not. at(')')) return
            p = p + 1
        else
            if (.not. type_spec()) return
        end if
        spec_end = p - 1
        ! The old CHARACTER*len form permits a comma before the
        ! entity list. With :: the comma introduces attributes.
        if (at(',') .and. spec_end >= first + 2) then
            if (spelling(text, lo, hi, first) == 'character' .and. spelling(text, lo, hi, first+1) == '*') then
                do start=p+1,last
                    if (spelling(text, lo, hi, start) == '::') exit
                end do
                if (start > last) p = p + 1
            end if
        end if
        na = 0
        pointer_attr = .false.
        parameter_attr = .false.
        do while (at(','))
            p = p + 1
            if (.not. read_attribute()) return
        end do
        separator = at('::')
        if (na > 0 .and. .not. separator) return
        if (separator) p = p + 1
        ne = 0
        do
            if (.not. read_entity()) return
            if (p > last) exit
            if (.not. at(',')) return
            p = p + 1
        end do

        ! Publish only complete matches, never a partial declaration.
        count = ne
        if (.not. present(decl)) return
        decl%spec = span(first, spec_end)
        decl%is_procedure = callable
        decl%is_parameter = parameter_attr
        decl%is_pointer = pointer_attr
        if (na == 0) then
            allocate(decl%attributes(0))
        else
            decl%attributes = attrs(:na)
        end if
        if (ne == 1) then
            decl%entities = [object]
        else
            decl%entities = objects(:ne)
        end if
    contains
        logical function read_attribute() result(ok)
            type(attribute_spec), allocatable :: more_attrs(:)
            integer :: start, kind

            ok = .false.
            if (p > last) return
            start = p
            kind = attribute_kind(spelling(text, lo, hi, p))
            select case (kind)
            case (attr_pointer, attr_private, attr_public, attr_optional, attr_protected, attr_save)
                if (kind == attr_pointer) pointer_attr = .true.
                p = p + 1
            case (attr_external, attr_intrinsic)
                if (proc) return
                callable = .true.
                p = p + 1
            case (attr_allocatable, attr_asynchronous, attr_contiguous, attr_parameter, attr_target, attr_value, attr_volatile)
                if (proc) return
                if (kind == attr_parameter) parameter_attr = .true.
                p = p + 1
            case (attr_dimension, attr_intent, attr_bind, attr_rank, attr_codimension)
                if (proc .and. kind /= attr_intent .and. kind /= attr_bind) return
                p = p + 1
                if (kind == attr_codimension) then
                    if (.not. at('[')) return
                else
                    if (.not. at('(')) return
                end if
                if (.not. consume_group()) return
            case (attr_pass, attr_nopass)
                if (.not. proc) return
                p = p + 1
                if (at('(')) then
                    if (kind == attr_nopass) return
                    if (.not. consume_group()) return
                end if
            case default
                return
            end select
            na = na + 1
            if (present(decl)) then
                if (na == 1) allocate(attrs(4))
                if (na > size(attrs)) then
                    allocate(more_attrs(2 * size(attrs)))
                    more_attrs(:na-1) = attrs
                    call move_alloc(more_attrs, attrs)
                end if
                attrs(na) = attribute_spec(span(start, p-1), kind)
            end if
            ok = .true.
        end function read_attribute

        logical function read_entity() result(ok)
            type(entity), allocatable :: more_objects(:)
            integer :: start, init

            ok = .false.
            if (p > last) return
            if (hash(p) == 0) return
            start = p
            p = p + 1
            if (present(decl)) object = entity()
            if (.not. proc) then
                if (at('(')) then
                    if (.not. consume_group()) return
                    if (present(decl)) object%shape_end = p - 1
                end if
                if (at('[')) then
                    if (.not. consume_group()) return
                    if (present(decl)) object%coshape_end = p - 1
                end if
                if (at('*')) then
                    if (.not. char_length()) return
                end if
            end if
            ne = ne + 1
            if (at('=') .or. at('=>')) then
                if (.not. separator) return
                if (proc .and. (.not. pointer_attr .or. at('='))) return
                init = p
                p = p + 1
                do while (p <= last)
                    select case(spelling(text, lo, hi, p))
                    case (',')
                        exit
                    case ('(','[','(/')
                        p = group_end(text, lo, hi, p, last) + 1
                        if (p == 1) return
                    case (')',']','/)')
                        return
                    case default
                        p = p + 1
                    end select
                end do
                if (p == init + 1) return
                if (present(decl)) object%initialization = span(init, p-1)
            end if
            if (present(decl)) then
                object%tokens = span(start, p-1)
                ! A long initializer may still declare just one object.
                if (ne == 1 .and. p <= last) allocate(objects(4))
                if (allocated(objects)) then
                    if (ne > size(objects)) then
                        allocate(more_objects(2 * size(objects)))
                        more_objects(:ne-1) = objects
                        call move_alloc(more_objects, objects)
                    end if
                    objects(ne) = object
                end if
            end if
            if (present(names)) names(ne) = start
            ok = .true.
        end function read_entity

        logical function at(literal)
            character(*), intent(in) :: literal
            at = p <= last
            if (at) at = matches_key(text, lo(p), hi(p), literal)
        end function

        logical function consume_group() result(ok)
            integer :: finish
            finish = group_end(text, lo, hi, p, last)
            ok = finish > p + 1
            if (ok) p = finish + 1
        end function

        logical function char_length() result(ok)
            p = p + 1
            ok = p <= last
            if (.not. ok) return
            if (at('(')) then
                ok = consume_group()
            else
                ok = all(text(lo(p)+1:hi(p)) >= '0' .and. text(lo(p)+1:hi(p)) <= '9')
                if (ok) p = p + 1
            end if
        end function

        logical function type_spec() result(ok)
            ok = .false.
            select case(spelling(text, lo, hi, p))
            case ('double')
                p = p + 1
                if (.not. at('precision')) return
                p = p + 1
            case ('doubleprecision','doublecomplex','byte')
                p = p + 1
            case ('type','class','typeof','classof')
                p = p + 1
                if (.not. at('(')) return
                if (.not. consume_group()) return
            case ('integer','real','logical','complex','character')
                p = p + 1
                if (at('(')) then
                    if (.not. consume_group()) return
                else if (at('*')) then
                    ! Numeric *size is a storage extension, not a KIND selector.
                    if (spelling(text, lo, hi, p-1) /= 'character') then
                        if (p == last) return
                        if (hash(p+1) /= 0 .or. spelling(text, lo, hi, p+1) == '(') return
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
