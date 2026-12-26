! USE (R1409) imports from a module. IMPORT (R870) controls access
! to the host. All positions are in the caller's semantic token view.
module association_syntax
    use intrinsic_modules, only: unspecified_module, intrinsic_module, nonintrinsic_module
    use declarations, only: span, spelling, group_end
    use semantic_views, only: semantic_source
    use procedure_headers, only: name_list, header_spec, read_procedure_header
    use syntax, only: statement
    implicit none
    private
    public :: use_spec, use_item, read_use, next_use_item, import_spec, read_import
    public :: isolated_interface, restricts_host
    public :: assignment_generic
    integer, parameter, public :: use_name = 1, use_rename = 2, use_generic = 3, use_operator_rename = 4
    integer, parameter, public :: import_all = 1, import_none = 2, import_only = 3, import_named = 4

    type use_spec
        integer :: nature = 0, module_token = 0, only = 0
        integer :: preference = unspecified_module
        logical :: standard = .false.
        type(span) :: list
    contains
        procedure :: wildcard
    end type

    type use_item
        integer :: kind = 0
        type(span) :: local, remote
    end type

    type import_spec
        integer :: mode = 0, keyword = 0
        type(span) :: names
    end type
contains
    ! R1508 in an interface, access list or ONLY list. ASSIGNMENT alone
    ! is also a legal ordinary identifier.
    logical function assignment_generic(v,t,last) result(found)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: t,last
        found=.false.
        if (t<1.or.t+3>last) return
        if (spelling(v%text,v%lo,v%hi,t)/='assignment') return
        found=spelling(v%text,v%lo,v%hi,t+1)=='('.and.spelling(v%text,v%lo,v%hi,t+2)=='='.and. &
            spelling(v%text,v%lo,v%hi,t+3)==')'
    end function

    ! Ordinary interface bodies default to IMPORT, NONE. A module
    ! procedure interface has the usual unrestricted host association.
    logical function isolated_interface(v, item, s)
        type(semantic_source), intent(in) :: v
        type(statement), intent(in) :: item
        integer, intent(in) :: s
        type(header_spec) :: header
        call read_procedure_header(v, item, s, header)
        isolated_interface = .not. header%module_prefix
    end function isolated_interface

    ! Plain named IMPORT adds access in an interface body. It does not
    ! narrow access in a contained procedure; ONLY does that (8.8).
    logical function restricts_host(spec, restricted)
        type(import_spec), intent(in) :: spec
        logical, intent(in) :: restricted
        select case (spec%mode)
        case (import_none, import_only)
            restricts_host = .true.
        case (import_all)
            restricts_host = .false.
        case default
            restricts_host = restricted
        end select
    end function restricts_host

    logical function wildcard(self)
        class(use_spec), intent(in) :: self
        wildcard = self%module_token /= 0 .and. self%only == 0
    end function wildcard

    ! Reading the head alone suffices for sizing the project use tables.
    function read_use(v, first, last) result(spec)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: first, last
        type(use_spec) :: spec
        integer :: t, module_token

        t = first + 1
        if (t > last) return
        if (spelling(v%text, v%lo, v%hi, t) == ',') then
            if (t + 3 > last) return
            if (spelling(v%text, v%lo, v%hi, t+2) /= '::') return
            spec%nature = t + 1
            select case (spelling(v%text, v%lo, v%hi, t+1))
            case ('intrinsic')
                spec%preference = intrinsic_module
            case ('non_intrinsic')
                spec%preference = nonintrinsic_module
            case default
                return
            end select
            t = t + 2
        end if
        if (spelling(v%text, v%lo, v%hi, t) == '::') t = t + 1
        if (t > last) return
        if (v%hash(t) == 0) return
        module_token = t
        if (spec%preference /= nonintrinsic_module) then
            select case (spelling(v%text, v%lo, v%hi, t))
            case ('iso_c_binding', 'iso_fortran_env', 'ieee_arithmetic', 'ieee_exceptions', 'ieee_features')
                spec%standard = .true.
            end select
        end if
        if (t < last) then
            if (t + 2 > last) return
            if (spelling(v%text, v%lo, v%hi, t+1) /= ',') return
            t = t + 2
            if (t < last) then
                if (spelling(v%text, v%lo, v%hi, t) == 'only' .and. spelling(v%text, v%lo, v%hi, t+1) == ':') then
                    spec%only = t
                    t = t + 2
                end if
            end if
            if (t <= last) spec%list = span(t, last)
        end if
        spec%module_token = module_token
    end function read_use

    ! Start at spec%list%first. Zero is end of list; -1 is malformed.
    ! Generic designators occupy a whole group, never ordinary name slots.
    logical function next_use_item(v, spec, cursor, item) result(found)
        type(semantic_source), intent(in) :: v
        type(use_spec), intent(in) :: spec
        integer, intent(inout) :: cursor
        type(use_item), intent(out) :: item
        integer :: t, last

        found = .false.
        if (cursor <= 0) return
        last = spec%list%last
        t = cursor
        cursor = -1
        if (.not. designator(item%local)) return
        if (t <= last) then
            if (spelling(v%text, v%lo, v%hi, t) == '=>') then
                t = t + 1
                if (.not. designator(item%remote)) return
            end if
        end if
        if (item%remote%first == 0) then
            if (spec%only == 0) return
            item%kind = merge(use_name, use_generic, item%local%first == item%local%last)
            item%remote = item%local
        else if (item%local%first == item%local%last) then
            if (item%remote%first /= item%remote%last) return
            item%kind = use_rename
        else
            if (item%remote%first == item%remote%last) return
            if (spelling(v%text, v%lo, v%hi, item%local%first) /= 'operator') return
            if (spelling(v%text, v%lo, v%hi, item%remote%first) /= 'operator') return
            item%kind = use_operator_rename
        end if
        if (t <= last) then
            if (t == last .or. spelling(v%text, v%lo, v%hi, t) /= ',') return
            cursor = t + 1
        else
            cursor = 0
        end if
        found = .true.
    contains
        logical function designator(tokens) result(ok)
            type(span), intent(out) :: tokens
            integer :: finish
            ok = .false.
            if (t > last) return
            if (v%hash(t) == 0) return
            tokens = span(t, t)
            t = t + 1
            if (t <= last) then
                if (spelling(v%text, v%lo, v%hi, t) == '(') then
                    finish = group_end(v%text, v%lo, v%hi, t, last)
                    if (finish <= t + 1) return
                    tokens%last = finish
                    t = finish + 1
                end if
            end if
            ok = .true.
        end function designator
    end function next_use_item

    function read_import(v, first, last) result(spec)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: first, last
        type(import_spec) :: spec
        integer :: t

        if (first == last) then
            spec%mode = import_all
            return
        end if
        t = first + 1
        select case (spelling(v%text, v%lo, v%hi, t))
        case (',')
            if (t == last) return
            spec%keyword = t + 1
            select case (spelling(v%text, v%lo, v%hi, t+1))
            case ('all', 'none')
                if (t + 1 /= last) return
                spec%mode = merge(import_all, import_none, spelling(v%text, v%lo, v%hi, t+1) == 'all')
                return
            case ('only')
                if (t + 3 > last) return
                if (spelling(v%text, v%lo, v%hi, t+2) /= ':') return
                t = t + 3
            case default
                return
            end select
        case ('::')
            t = t + 1
        end select
        if (t > last) return
        if (.not. name_list(v, t, last, .false.)) return
        spec%mode = merge(import_only, import_named, spec%keyword /= 0)
        spec%names = span(t, last)
    end function read_import
end module association_syntax
