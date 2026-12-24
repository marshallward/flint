! Statement and scope metadata shared by tag and documentation consumers.
module syntax
    use iso_c_binding, only: c_bool
    use declarations, only: declaration, parse_declaration, spelling, keyword_length
    use program_units, only: unit, unit_cursor, collect_units
    use statement_heads, only: statement_head, classify_head, action_kind, keyword_kind, single_statement
    use flint_statements, only: stmt_arithmetic_if, stmt_assignment, stmt_block, stmt_block_data, stmt_branch, &
        stmt_contains, stmt_declaration, stmt_do, stmt_empty, stmt_end, stmt_end_block_data, stmt_end_construct, &
        stmt_format, stmt_guard, stmt_if, stmt_implicit, stmt_import, stmt_interface, stmt_label, stmt_namelist, stmt_other, &
        stmt_parameter, stmt_procedure, stmt_program, stmt_select, stmt_type, stmt_type_parameter, stmt_use, &
        stmt_where
    implicit none
    private
    public :: statement, classify, intrinsic_name
    public :: unit, collect_units
    public :: statement_head, classify_head, action_kind, unit_cursor

    type statement
        integer :: code=0, scope=0, name=0, closing=0
        ! Parent includes executable constructs; scope tracks name ownership.
        integer :: parent=0, action=0
        logical :: opens=.false.
        logical(c_bool) :: shared_terminal=.false.
        ! Conservative scan boundary, including unrecognized actions. A
        ! statement-function candidate still needs its surrounding scope.
        logical(c_bool) :: may_execute=.false.
        character :: tag='E'
        ! action is the token index of an embedded statement, zero if absent.
        integer :: kind = stmt_other, action_kind = stmt_other
        ! Only declarations need the two span-array descriptors.
        type(declaration), allocatable :: decl
    end type
contains
    logical function intrinsic_name(name)
        character(*), intent(in) :: name
        select case(name)
        include 'intrinsics.inc'
        case default
            intrinsic_name = .false.
        end select
    end function

    subroutine classify(text,lo,hi,hash,stmt,units,items)
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),stmt(:)
        type(unit), intent(in) :: units(:)
        type(statement), allocatable, intent(out) :: items(:)
        type(statement_head) :: head
        type(unit_cursor) :: cursor
        integer :: s,first,last,p,t,u,scope,container,label,extra,data_start
        character(keyword_length) :: word,next
        logical :: opening,terminal

        ! Scopes without headers live after the physical statements. No
        ! token, statement number or source span is synthesized for them.
        extra=size(stmt)-1
        allocate(items(0:extra+count(units%keyword==0)))
        items(0)%tag = 'P'
        scope = 0
        container=0
        data_start=0
        do s = 1,size(stmt)-1
            first = stmt(s)+1
            last = stmt(s+1)
            call cursor%advance(units,s)
            u=cursor%opening
            opening=u>0
            if (opening) then
                if (units(u)%keyword==0) then
                    extra=extra+1
                    scope=extra
                    container=extra
                    items(scope)%kind = stmt_program
                    items(scope)%tag='P'
                    items(scope)%code=first
                    items(scope)%closing=units(u)%closing
                    opening=.false.
                end if
            end if
            items(s)%parent=container
            items(s)%scope=scope
            if (first>last) then
                items(s)%code=first
                items(s)%kind = stmt_empty
                items(s)%tag=' '
                cycle
            end if
            head=classify_head(text,lo,hi,hash,first,last)
            p=head%code
            label=head%label
            items(s)%code = p
            items(s)%may_execute = .true.
            if (container /= scope .or. items(scope)%kind == stmt_block) items(s)%tag = 'e'
            if (p > last) cycle
            word = head%keyword
            next = head%second
            if (label /= 0) then
                ! Several legacy DO loops may share one terminal statement.
                terminal=.false.
                do while (items(container)%kind == stmt_do)
                    t=items(container)%code+1
                    if (t>stmt(container+1)) exit
                    if (label_key(t)/=label_key(label)) exit
                    items(container)%closing=s
                    if (terminal) items(s)%shared_terminal=.true.
                    items(s)%parent=container
                    items(s)%tag = 'C'
                    terminal=.true.
                    container=items(container)%parent
                end do
                if (terminal.and.(word=='enddo'.or.(word=='end'.and.next=='do'))) then
                    items(s)%kind = stmt_end_construct
                    cycle
                end if
            end if
            ! Keywords are legal names, even with subscripts or components.
            if (head%assignment) then
                items(s)%kind = stmt_assignment
                cycle
            end if
            ! BLOCK DATA is skipped by the program-unit index. Pair its
            ! statements here without manufacturing a main program or
            ! treating END BLOCK DATA as the end of a local BLOCK.
            if (scope==0) then
                if (word=='blockdata'.or.(word=='block'.and.next=='data')) then
                    items(s)%kind = stmt_block_data
                    data_start=s
                    cycle
                end if
                if (data_start/=0) then
                    if (word=='endblockdata'.or.(word=='endblock'.and.next=='data').or. &
                        (word=='end'.and.(p==last.or.next=='blockdata'.or.next=='block'))) then
                        items(s)%kind = stmt_end_block_data
                        items(data_start)%closing=s
                        data_start=0
                        cycle
                    end if
                end if
            end if
            ! SELECT CASE and SELECT TYPE allow the separating blank to
            ! be omitted. Keep the original token for offsets and names.
            if (word=='selectcase'.or.word=='selecttype'.or.word=='selectrank') word='select'
            if (word=='changeteam') then
                word='change'
                next='team'
            end if
            if (opening) then
                call begin_scope(units(u)%kind,units(u)%name)
                items(s)%closing=units(u)%closing
                cycle
            end if
            if (cursor%closing.or.head%scope_delta<0) then
                if (head%scope_delta<0) then
                    if (word=='end') then
                        if (stmt_label(items(scope)%kind) /= next) cycle
                    else if (stmt_label(items(scope)%kind) /= word(4:)) then
                        cycle
                    end if
                end if
                items(s)%kind = stmt_end
                if (items(scope)%kind == stmt_block) items(s)%kind = stmt_end_construct
                items(s)%tag = items(scope)%tag
                items(s)%may_execute = items(scope)%may_execute
                items(s)%parent=scope
                if (scope > 0) then
                    items(scope)%closing = s
                    container=items(scope)%parent
                    scope = items(scope)%scope
                end if
                cycle
            end if
            if (head%scope_delta>0.and.word=='block') then
                call begin_scope('block',0)
                items(s)%tag='C'
                cycle
            else if (head%scope_delta>0.and.word/='type') then
                call begin_scope('interface',merge(p+1,0,word == 'interface' .and. p < last))
                cycle
            else if (head%scope_delta>0) then
                t = p+1
                do while (t <= last)
                    if (token(t) == '::') exit
                    t = t+1
                end do
                call begin_scope('type',merge(t+1,p+1,t < last))
                cycle
            end if
            select case(word)
            case ('integer','real','logical','complex','double','doubleprecision','doublecomplex','byte', &
                  'character','class','type','typeof','classof','procedure')
                allocate(items(s)%decl)
                call parse_declaration(text,lo,hi,hash,p,last,items(s)%decl)
                if (allocated(items(s)%decl%entities)) then
                    call specification('D')
                    items(s)%kind = stmt_declaration
                    cycle
                end if
                deallocate(items(s)%decl)
                if (word /= 'procedure' .and. next /= 'is' .and. next /= 'default') then
                    call specification('X')
                    if (word == 'integer' .and. items(scope)%kind == stmt_type) then
                        t=max(p,head%first_group_end)+1
                        if (t<last) then
                            if (token(t)==','.and.(token(t+1)=='kind'.or.token(t+1)=='len')) items(s)%kind = stmt_type_parameter
                        end if
                    end if
                    cycle
                end if
            end select
            select case(word)
            case ('use')
                call specification('U')
                items(s)%kind = stmt_use
            case ('implicit')
                call specification('I')
                items(s)%kind = stmt_implicit
            case ('import')
                call specification('i')
                items(s)%kind = stmt_import
            case ('contains')
                items(s)%tag = merge('d', items(scope)%tag, items(scope)%kind == stmt_type)
                items(s)%may_execute = items(scope)%may_execute
                items(s)%kind = stmt_contains
            case ('public','private','data','generic','final')
                call specification('d')
                items(s)%kind = keyword_kind(word)
            case ('module','procedure')
                call specification('X')
                if (items(scope)%kind == stmt_interface) items(s)%tag = 'P'
                if (items(scope)%kind == stmt_type) items(s)%tag = 'd'
                items(s)%kind = stmt_procedure
            case ('parameter')
                call specification('p')
                items(s)%kind = stmt_parameter
            case ('namelist')
                call specification('N')
                items(s)%kind = stmt_namelist
            case ('optional','external','dimension','save','intrinsic','allocatable','asynchronous', &
                  'bind','codimension','common','contiguous','equivalence','intent','pointer', &
                  'protected','target','value','volatile','enumerator','sequence')
                call specification('X')
                items(s)%kind = keyword_kind(word)
            case ('format','entry','include')
                items(s)%kind = keyword_kind(word)
                items(s)%may_execute = items(s)%kind /= stmt_format
            case ('if','do','where','forall','select','associate','critical','change','enum','enumeration','enumerationtype')
                if (word=='enumeration'.and.next/='type') cycle
                if (word=='enumerationtype') word='enumeration'
                if (word=='if'.or.word=='where'.or.word=='forall') then
                    if (next/='(') cycle
                    t=head%first_group_end
                    if (t==0) cycle
                    if (word=='if'.and.t==last) cycle
                    if (t<last) then
                        if (head%arithmetic_if) then
                            items(s)%kind = stmt_arithmetic_if
                            cycle
                        end if
                        if (word/='if'.or.t+1/=last.or.token(last)/='then') then
                            items(s)%kind = single_statement(word)
                            items(s)%action = t + 1
                            items(s)%action_kind = action_kind(classify_head(text,lo,hi,hash,t+1,last))
                            cycle
                        end if
                    end if
                end if
                if (word=='change'.and.next/='team') cycle
                items(s)%kind = keyword_kind(word)
                items(s)%tag='C'
                items(s)%opens=.true.
                container=s
            case ('else','elseif','elsewhere')
                if (items(container)%kind == stmt_if .or. items(container)%kind == stmt_where) items(s)%kind = stmt_branch
            case ('case','type','class','rank')
                if (items(container)%kind == stmt_select) items(s)%kind = stmt_guard
            case ('end','endif','enddo','endwhere','endforall','endselect','endassociate','endcritical','endteam', &
                  'endenum','endenumeration')
                if (word=='end'.and.next=='file') then
                    items(s)%kind=action_kind(head)
                    cycle
                end if
                if (word/='end') next=word(4:)
                if (next=='team') next='change'
                if (next=='enumerationtype') next='enumeration'
                if (container /= scope .and. stmt_label(items(container)%kind) == next) then
                    items(container)%closing=s
                    container=items(container)%parent
                    items(s)%tag = 'C'
                    items(s)%kind = stmt_end_construct
                end if
            case default
                items(s)%kind=action_kind(head)
            end select
        end do
    contains
        function token(i) result(value)
            integer, intent(in) :: i
            character(keyword_length) :: value
            value = spelling(text,lo,hi,i)
        end function

        function label_key(i) result(key)
            integer, intent(in) :: i
            character(keyword_length) :: key
            ! A statement label is a number: DO 010 and 10 CONTINUE match.
            key=token(i)
            key=key(max(1,verify(key,'0')):)
        end function

        subroutine specification(marker)
            character, intent(in) :: marker
            items(s)%tag = marker
            items(s)%may_execute = .false.
        end subroutine

        subroutine begin_scope(kind,name)
            character(*), intent(in) :: kind
            integer, intent(in) :: name
            items(s)%kind = keyword_kind(kind)
            items(s)%may_execute = items(s)%kind == stmt_block
            items(s)%tag = achar(iachar(kind(:1))-32)
            items(s)%opens=.true.
            if (name > 0 .and. name <= last) items(s)%name = name
            scope = s
            container=s
        end subroutine

    end subroutine
end module
