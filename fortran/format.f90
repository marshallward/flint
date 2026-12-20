module formatting
    use iso_fortran_env, only: error_unit
    use bulk_scanner, only: fold_span, matches_key
    use declarations, only: spelling
    use syntax, only: intrinsic_name, block_boundary, unit, statement_head, classify_head
    use source_edits
    implicit none
    private
    public :: policy, rules, select_rules, propose_spacing
    public :: assignment, operators, commas, indentation, addition
    public :: trailing, statement_length, line_length, mixed_indent, statement_tabs
    integer, parameter :: assignment=1, operators=2, commas=3
    integer, parameter :: indentation=4, addition=5
    integer, parameter :: trailing=6, statement_length=7, line_length=8, mixed_indent=9, statement_tabs=10
    character(25), parameter :: rules(*) = [character(25) :: &
        'assignment-spacing','operator-spacing','callable-comma-spacing','indentation','real-addition-parentheses', &
        'trailing-whitespace','statement-length','line-length','mixed-indentation','statement-tabs']
    type policy
        logical :: strict(size(rules))=.false., controls=.false., diff=.false., write_file=.false.
        logical :: module_contents=.false., strict_set=.false., controls_set=.false.
        integer :: width=4, continuation=0, declaration=0
        logical :: enabled(size(rules))=.true.
        logical :: only(size(rules))=.false., skip(size(rules))=.false.
        character(:), allocatable :: excluded
    end type
    type group
        logical :: callable, compact, generic, arguments
    end type
contains
    subroutine select_rules(names,selected)
        character(*), intent(in) :: names
        logical, intent(inout) :: selected(:)
        character(:), allocatable :: name
        integer :: first,last
        first = 1
        do
            last = index(names(first:),',')+first-1
            if (last < first) last = len(names)+1
            name = trim(adjustl(names(first:last-1)))
            if (.not. any(rules == name)) then
                write(error_unit,'(a)') 'flint format: unknown rule: '//name
                stop 2, quiet=.true.
            end if
            selected = selected .or. rules == name
            if (last > len(names)) exit
            first = last+1
        end do
    end subroutine

    subroutine propose_spacing(opts,path,text,lo,hi,hash,stmt,decl,units,changes,n,ok)
        type(policy), intent(in) :: opts
        character(*), intent(in) :: path
        character, contiguous, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),stmt(:),decl(:)
        type(unit), intent(in) :: units(:)
        logical, intent(out) :: ok
        integer, intent(out) :: n
        logical :: enabled(size(rules)),loop,call_stmt,prefix,unary,arithmetic,op,argument,compact,callable
        type(group), allocatable :: stack(:)
        type(edit), allocatable, intent(out) :: changes(:)
        character(:), allocatable, target :: window(:)
        character(:), pointer :: word,prior,before
        integer :: s,first,last,j,depth,code,scope,u,current,variables,nt
        integer, allocatable :: variable(:),base(:)
        type(statement_head) :: head
        logical :: header,decl_candidate

        ok = .true.
        n = 0
        enabled = opts%enabled
        if (.not. any(enabled(:commas)) .or. size(stmt) <= 1) return
        allocate(stack(0:maxval(stmt(2:)-stmt(:size(stmt)-1))))
        nt=stmt(size(stmt))
        allocate(changes(nt))
        ! Keep exact-length views of three successive folded spellings.
        ! Rotating the slots avoids reallocating strings for each token.
        allocate(character(maxval(hi(:nt)-lo(:nt))) :: window(3))
        allocate(variable(size(changes)),base(size(stmt)))
        u = 1
        current = 0
        variables = 0
        scope = 0
        do s = 1,size(stmt)-1
            first = stmt(s)+1
            last = stmt(s+1)
            header = .false.
            if (u<=size(units)) then
                if (units(u)%first==s) then
                    scope=scope+1
                    base(scope)=variables
                    header=units(u)%keyword/=0
                    current=u
                    u=u+1
                end if
            end if
            if (current>0) then
                if (units(current)%closing==s) then
                    if (scope > 0) then
                        variables = base(scope)
                        scope = scope-1
                    end if
                    current=units(current)%parent
                end if
            end if
            head=classify_head(text,lo,hi,hash,first,last)
            code=head%code
            if (code > last) cycle
            select case(block_boundary(text,lo,hi,head,last))
            case (1)
                scope=scope+1
                base(scope)=variables
            case (-1)
                if (scope>0) then
                    variables=base(scope)
                    scope=scope-1
                end if
            end select
            if (head%keyword=='format'.or.head%keyword=='data') cycle
            loop = head%keyword == 'do'
            decl_candidate = decl(s) /= 0 .and. .not.head%assignment
            prefix = decl_candidate
            if (prefix .and. .not. header .and. enabled(commas)) call remember_variables()
            call_stmt = head%keyword=='call'
            unary = .true.
            depth = 0
            stack(0) = group(.false.,.false.,.false.,.false.)
            prior => window(1)(:0)
            before => window(1)(:0)
            do j = code,last
                word => window(mod(j,3)+1)(:hi(j)-lo(j))
                call fold_span(text,lo(j),hi(j),word)
                op = .false.
                if (depth==0.and.head%keyword=='if'.and.prior==')'.and.word=='call') call_stmt=.true.
                select case(word)
                case ('::')
                    prefix = .false.
                case ('(','[','(/','{')
                    argument = .false.
                    callable = .false.
                    if (j > code .and. word == '(') then
                        argument = hash(j-1) /= 0
                        select case(prior)
                        case ('associate','do','else','elseif','forall','if','select','where','while')
                            argument = .false.
                        end select
                        if (argument .and. .not.decl_candidate .and. .not. header .and. enabled(commas)) then
                            if (call_stmt .and. depth == 0) then
                                callable = .true.
                                call_stmt = .false.
                            else if (before /= '%') then
                                callable = function_group(j-1)
                            end if
                            if (allocated(opts%excluded)) then
                                if (index(opts%excluded,','//prior//',') /= 0) callable = .false.
                            end if
                        end if
                    end if
                    compact = stack(depth)%compact .or. argument .or. word /= '('
                    stack(depth+1) = group(callable,compact,prior == 'operator' .or. prior == 'assignment',argument)
                    depth = depth+1
                case (')',']','/)', '}')
                    depth = max(0,depth-1)
                case ('=')
                    if (stack(depth)%generic) then
                        ! The equals sign in ASSIGNMENT(=) is part of its name.
                    else if ((loop .and. depth == 0) .or. &
                        (depth > 0 .and. before == ',' .and. .not. stack(depth)%arguments)) then
                        if (opts%controls) call around(assignment,'')
                    else if (depth > 0 .and. j > code) then
                        if (hash(j-1) /= 0) call around(assignment,'')
                    else
                        call around(assignment,' ')
                    end if
                case (',')
                    if (loop .and. opts%controls .and. depth == 0) then
                        call gap(j,assignment,'')
                    else if (stack(depth)%callable) then
                        call gap(j,commas,' ')
                    end if
                case default
                    arithmetic = .false.
                    select case(word)
                    case ('+','-','*','/')
                        arithmetic = .true.
                        op = .true.
                    case ('=>','<','>','<=','>=','==','/=')
                        op = .true.
                    case ('.true.','.false.')
                    case default
                        if (len(word) >= 3) op = word(1:1) == '.' .and. word(len(word):) == '.'
                    end select
                    if (arithmetic .and. (loop .or. stack(depth)%compact)) op = .false.
                    if (word=='+' .or. word=='-') then
                        if (exponent_sign()) op=.false.
                    end if
                    if (word == '*' .and. (prior == 'print' .or. prior == 'read')) op = .false.
                    if (op .and. .not. prefix .and. .not. stack(depth)%generic) then
                        if (unary .and. (word == '+' .or. word == '-')) then
                            call gap(j,operators,'')
                        else if (word == '.not.') then
                            call gap(j,operators,' ')
                        else
                            call around(operators,' ')
                        end if
                    end if
                end select
                select case(word)
                case ('(','[','{','(/',',',':','::','=','**','//')
                    unary = .true.
                case default
                    unary = op
                end select
                before => prior
                prior => word
            end do
        end do
    contains
        ! A continuation can split 1.0Q-2 immediately before the Q or
        ! immediately after it. Never space that sign as a binary operator.
        logical function exponent_sign() result(found)
            integer :: t
            found=.false.
            if (j<=code.or.len(prior)==0) return
            if (index('edq',prior(len(prior):))==0) return
            t=j-1
            if (len(prior)==1) t=t-1
            if (t<code) return
            if (index('0123456789.',text(lo(t)+1))==0) return
            if (hi(t)>=lo(t+1)) return
            found=text(hi(t)+1)=='&'.and.text(lo(t+1))=='&'
        end function

        ! Track declared objects in this scope and its hosts. A name followed
        ! by parentheses in an expression may be a subscript, not a call.
        subroutine remember_variables()
            integer :: t,start,level
            logical :: expect_name
            start = code+1
            do t = code+1,last
                if (matches_key(text,lo(t),hi(t),'::')) then
                    start = t+1
                    exit
                end if
            end do
            level = 0
            expect_name = .true.
            do t = start,last
                select case(spelling(text,lo,hi,t))
                case ('(','[','(/')
                    level = level+1
                case (')',']','/)')
                    level = max(level-1,0)
                case (',')
                    if (level == 0) expect_name = .true.
                case default
                    if (level /= 0 .or. .not. expect_name .or. hash(t) == 0) cycle
                    variables = variables+1
                    variable(variables) = t
                    expect_name = .false.
                end select
            end do
        end subroutine

        logical function function_group(t) result(found)
            integer, intent(in) :: t
            integer :: v
            found = .false.
            select case(prior)
            case ('read','write','open','close','inquire','backspace','rewind','endfile','flush','wait', &
                  'nullify','case','type','operator','assignment','result','bind')
                return
            end select
            do v = variables,1,-1
                if (hash(variable(v)) /= hash(t)) cycle
                if (matches_key(text,lo(variable(v)),hi(variable(v)),prior)) return
            end do
            found = t > code .or. intrinsic_name(prior)
        end function

        subroutine around(rule,replacement)
            integer, intent(in) :: rule
            character(*), intent(in) :: replacement
            call gap(j-1,rule,replacement)
            call gap(j,rule,replacement)
        end subroutine

        subroutine gap(t,rule,replacement)
            integer, intent(in) :: t,rule
            character(*), intent(in) :: replacement
            integer :: a,b,p
            if (.not. enabled(rule) .or. t < first .or. t >= last) return
            a = hi(t)
            b = lo(t+1)
            if (len(replacement) > 0 .and. b > a .and. .not. opts%strict(rule)) return
            ! Never replace comments, directive lines or continuation markers.
            do p = a+1,b
                if (text(p) == ' ' .or. text(p) == achar(9)) cycle
                if (rule /= commas .or. .not. opts%strict(rule) .or. text(p) /= '&') return
                if (p >= b) return
                if (text(p+1) /= achar(10) .and. text(p+1) /= achar(13)) return
                b = p-1
                exit
            end do
            if (b-a == len(replacement)) then
                if (b == a) return
                if (text(b) == ' ') return
            end if
            if (n > 0) then
                if (changes(n)%first == a) then
                    if (len(changes(n)%replacement) /= len(replacement)) then
                        ok = .false.
                        write(error_unit,'(a)') path//': conflicting spacing edits'
                    end if
                    return
                end if
            end if
            n = n+1
            changes(n) = edit(a,b,rule,replacement)
        end subroutine
    end subroutine
end module
