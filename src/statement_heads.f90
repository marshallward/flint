! Recognize statement heads without constructing declarations or scopes.
module statement_heads
    use declarations, only: spelling, keyword_length, group_end
    use flint_statements, only: stmt_allocatable, stmt_allocate, stmt_arithmetic_if, stmt_assign, stmt_assignment, &
        stmt_associate, stmt_asynchronous, stmt_backspace, stmt_bind, stmt_block, stmt_call, stmt_change, &
        stmt_close, stmt_codimension, stmt_common, stmt_contiguous, stmt_continue, stmt_critical, stmt_cycle, &
        stmt_data, stmt_deallocate, stmt_dimension, stmt_do, stmt_endfile, stmt_entry, stmt_enum, &
        stmt_enumeration, stmt_enumerator, stmt_equivalence, stmt_error_stop, stmt_event_post, stmt_event_wait, &
        stmt_exit, stmt_external, stmt_fail_image, stmt_final, stmt_flush, stmt_forall, stmt_forall_stmt, &
        stmt_form_team, stmt_format, stmt_function, stmt_generic, stmt_goto, stmt_if, stmt_if_stmt, stmt_include, &
        stmt_inquire, stmt_intent, stmt_interface, stmt_intrinsic, stmt_lock, stmt_module, stmt_notify_wait, &
        stmt_nullify, stmt_open, stmt_optional, stmt_other, stmt_pause, stmt_pointer, stmt_print, stmt_private, &
        stmt_procedure, stmt_program, stmt_protected, stmt_public, stmt_read, stmt_return, stmt_rewind, stmt_save, &
        stmt_select, stmt_sequence, stmt_stop, stmt_submodule, stmt_subroutine, stmt_sync_all, stmt_sync_images, &
        stmt_sync_memory, stmt_sync_team, stmt_target, stmt_type, stmt_unlock, stmt_value, stmt_volatile, &
        stmt_wait, stmt_where, stmt_where_stmt, stmt_write
    implicit none
    private
    public :: statement_head, classify_head, action_kind, keyword_kind, single_statement

    ! Common to physical spacing edits and expanded statement analysis.
    ! A designator on the left of an assignment is never a keyword.
    type statement_head
        integer :: label=0, code=0, scope_delta=0, first_group_end=0
        character(keyword_length) :: keyword='', second=''
        logical :: assignment=.false., arithmetic_if=.false.
    end type
contains
    function classify_head(text,lo,hi,hash,first,last) result(head)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),first,last
        type(statement_head) :: head
        integer :: p,i,finish
        character(keyword_length) :: part

        head%code=first
        if (first>last) return
        p=first
        if (all(text(lo(p)+1:hi(p))>='0'.and.text(lo(p)+1:hi(p))<='9')) then
            head%label=p
            p=p+1
        end if
        if (p+2<=last) then
            if (spelling(text,lo,hi,p+1)==':') p=p+2
        end if
        head%code=p
        if (p>last) return
        head%keyword=spelling(text,lo,hi,p)
        if (hash(p)==0) return
        if (p<last) head%second=spelling(text,lo,hi,p+1)
        part=head%second
        i=p+1
        do while(i<last)
            if (i>p+1) part=spelling(text,lo,hi,i)
            select case(part)
            case ('=','=>')
                head%assignment=.true.
                head%keyword=''
                return
            case ('%')
                if (hash(i+1)==0) return
                i=i+2
            case ('(','[')
                finish=group_end(text,lo,hi,i,last)
                if (finish==0) return
                if (i==p+1) head%first_group_end=finish
                i=finish+1
            case default
                exit
            end select
        end do
        select case(head%keyword)
        case ('if')
            ! A legacy three-way branch can itself be the action of a
            ! logical IF. Recognize its labels in both contexts.
            i=head%first_group_end
            if (i>0.and.i+5==last) then
                if (spelling(text,lo,hi,i+2)==','.and.spelling(text,lo,hi,i+4)==',') then
                    head%arithmetic_if=.true.
                    do finish=i+1,last,2
                        if (.not.all(text(lo(finish)+1:hi(finish))>='0'.and. &
                                     text(lo(finish)+1:hi(finish))<='9')) head%arithmetic_if=.false.
                    end do
                end if
            end if
        case ('type')
            if (head%second/='('.and.head%second/='is') head%scope_delta=1
        case ('interface')
            head%scope_delta=1
        case ('abstract')
            if (head%second=='interface') head%scope_delta=1
        case ('block')
            if (p==last) head%scope_delta=1
        case ('endtype','endinterface')
            head%scope_delta=-1
        case ('endblock')
            if (p==last.or.last==p+1) head%scope_delta=-1
        case ('end')
            if (head%second=='type'.or.head%second=='interface'.or.head%second=='block') head%scope_delta=-1
        end select
    end function

    ! The same action can occur on its own or following a logical IF.
    ! Dispatch only after classify_head has ruled out a designator on
    ! the left of = or =>. No expression or operand validation here.
    pure function action_kind(head) result(kind)
        type(statement_head), intent(in) :: head
        integer :: kind
        kind = stmt_other
        if (head%assignment) then
            kind = stmt_assignment
            return
        end if
        select case(head%keyword)
        case ('allocate')
            kind = stmt_allocate
        case ('deallocate')
            kind = stmt_deallocate
        case ('nullify')
            kind = stmt_nullify
        case ('call')
            kind = stmt_call
        case ('continue')
            kind = stmt_continue
        case ('cycle')
            kind = stmt_cycle
        case ('exit')
            kind = stmt_exit
        case ('return')
            kind = stmt_return
        case ('stop')
            kind = stmt_stop
        case ('read')
            kind = stmt_read
        case ('write')
            kind = stmt_write
        case ('print')
            kind = stmt_print
        case ('open')
            kind = stmt_open
        case ('close')
            kind = stmt_close
        case ('inquire')
            kind = stmt_inquire
        case ('flush')
            kind = stmt_flush
        case ('wait')
            kind = stmt_wait
        case ('rewind')
            kind = stmt_rewind
        case ('backspace')
            kind = stmt_backspace
        case ('endfile')
            kind = stmt_endfile
        case ('goto')
            kind = stmt_goto
        case ('lock')
            kind = stmt_lock
        case ('unlock')
            kind = stmt_unlock
        case ('assign')
            kind = stmt_assign
        case ('pause')
            kind = stmt_pause
        case ('go')
            if (head%second == 'to') kind = stmt_goto
        case ('end')
            if (head%second == 'file') kind = stmt_endfile
        case ('error')
            if (head%second == 'stop') kind = stmt_error_stop
        case ('errorstop')
            kind = stmt_error_stop
        case ('fail')
            if (head%second == 'image') kind = stmt_fail_image
        case ('failimage')
            kind = stmt_fail_image
        case ('form')
            if (head%second == 'team') kind = stmt_form_team
        case ('formteam')
            kind = stmt_form_team
        case ('sync')
            select case (head%second)
            case ('all')
                kind = stmt_sync_all
            case ('images')
                kind = stmt_sync_images
            case ('memory')
                kind = stmt_sync_memory
            case ('team')
                kind = stmt_sync_team
            end select
        case ('syncall')
            kind = stmt_sync_all
        case ('syncimages')
            kind = stmt_sync_images
        case ('syncmemory')
            kind = stmt_sync_memory
        case ('syncteam')
            kind = stmt_sync_team
        case ('event')
            if (head%second == 'post') kind = stmt_event_post
            if (head%second == 'wait') kind = stmt_event_wait
        case ('eventpost')
            kind = stmt_event_post
        case ('eventwait')
            kind = stmt_event_wait
        case ('notify')
            if (head%second == 'wait') kind = stmt_notify_wait
        case ('notifywait')
            kind = stmt_notify_wait
        case ('where','forall')
            if (head%first_group_end/=0) kind = single_statement(head%keyword)
        case ('if')
            if (head%arithmetic_if) kind = stmt_arithmetic_if
        end select
    end function action_kind

    pure integer function single_statement(keyword) result(kind)
        character(*), intent(in) :: keyword

        select case (keyword)
        case ('if')
            kind = stmt_if_stmt
        case ('where')
            kind = stmt_where_stmt
        case ('forall')
            kind = stmt_forall_stmt
        case default
            kind = stmt_other
        end select
    end function single_statement

    ! Only called after disambiguating declarations, assignments and
    ! compound keywords. The sparse unit index supplies its own spelling.
    integer function keyword_kind(keyword) result(kind)
        character(*), intent(in) :: keyword

        select case (keyword)
        case ('program')
            kind = stmt_program
        case ('module')
            kind = stmt_module
        case ('submodule')
            kind = stmt_submodule
        case ('function')
            kind = stmt_function
        case ('subroutine')
            kind = stmt_subroutine
        case ('procedure')
            kind = stmt_procedure
        case ('interface')
            kind = stmt_interface
        case ('type')
            kind = stmt_type
        case ('block')
            kind = stmt_block
        case ('public')
            kind = stmt_public
        case ('private')
            kind = stmt_private
        case ('data')
            kind = stmt_data
        case ('generic')
            kind = stmt_generic
        case ('final')
            kind = stmt_final
        case ('optional')
            kind = stmt_optional
        case ('external')
            kind = stmt_external
        case ('dimension')
            kind = stmt_dimension
        case ('save')
            kind = stmt_save
        case ('intrinsic')
            kind = stmt_intrinsic
        case ('allocatable')
            kind = stmt_allocatable
        case ('asynchronous')
            kind = stmt_asynchronous
        case ('bind')
            kind = stmt_bind
        case ('codimension')
            kind = stmt_codimension
        case ('common')
            kind = stmt_common
        case ('contiguous')
            kind = stmt_contiguous
        case ('equivalence')
            kind = stmt_equivalence
        case ('intent')
            kind = stmt_intent
        case ('pointer')
            kind = stmt_pointer
        case ('protected')
            kind = stmt_protected
        case ('target')
            kind = stmt_target
        case ('value')
            kind = stmt_value
        case ('volatile')
            kind = stmt_volatile
        case ('enumerator')
            kind = stmt_enumerator
        case ('sequence')
            kind = stmt_sequence
        case ('format')
            kind = stmt_format
        case ('entry')
            kind = stmt_entry
        case ('include')
            kind = stmt_include
        case ('if')
            kind = stmt_if
        case ('do')
            kind = stmt_do
        case ('where')
            kind = stmt_where
        case ('forall')
            kind = stmt_forall
        case ('select')
            kind = stmt_select
        case ('associate')
            kind = stmt_associate
        case ('critical')
            kind = stmt_critical
        case ('change')
            kind = stmt_change
        case ('enum')
            kind = stmt_enum
        case ('enumeration')
            kind = stmt_enumeration
        case default
            error stop 'syntax: unknown statement keyword'
        end select
    end function keyword_kind
end module statement_heads
