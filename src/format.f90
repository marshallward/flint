module formatting
    use termination, only: exit_status
    use iso_fortran_env, only: error_unit, output_unit
    use bulk_scanner, only: fold_span, directive, lower
    use conditions, only: environment, identifier, whitespace
    use symbols, only: local_names
    use binding_maps, only: binding_result, binding_map, unbound, opaque_binding, projected
    use semantic_views, only: occurrence_set
    use syntax, only: intrinsic_name, unit_cursor, statement_head, classify_head
    use frontend, only: source_index, token_view, analysis_tokens
    use source_edits, only: edit_batch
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
    contains
        procedure :: diagnostic_unit
    end type
    type group
        logical :: callable, compact, generic, arguments
        logical :: protected=.false.
    end type
contains
    integer function diagnostic_unit(self)
        class(policy), intent(in) :: self
        diagnostic_unit=merge(error_unit,output_unit,self%diff)
    end function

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
                call exit_status(2)
            end if
            selected = selected .or. rules == name
            if (last > len(names)) exit
            first = last+1
        end do
    end subroutine

    subroutine propose_spacing(opts,tokens,idx,linked,changes,ok)
        type(policy), intent(in) :: opts
        type(token_view), intent(in) :: tokens
        type(source_index), target, intent(in) :: idx
        type(binding_map), intent(in) :: linked
        character, contiguous, pointer :: text(:)
        integer, contiguous, pointer :: lo(:),hi(:),hash(:),stmt(:),source_hi(:)
        type(token_view) :: v
        logical, intent(out) :: ok
        logical :: enabled(size(rules)),loop,call_stmt,prefix,unary,arithmetic,op,argument,compact,callable
        type(group), allocatable :: stack(:)
        type(edit_batch), intent(out) :: changes
        character(:), allocatable, target :: window(:)
        character(:), pointer :: word,prior,before
        integer :: s,first,last,j,depth,code,scope,nt,extra,position,finish,next
        integer, allocatable :: scratch(:)
        type(local_names) :: names
        type(statement_head) :: head,semantic
        type(unit_cursor) :: cursor
        logical :: header,decl_candidate,expanded,unknown_macros
        type(environment) :: raw_macros

        ok=linked%valid_for(idx%view)
        if (.not.ok) return
        enabled = opts%enabled
        if (.not. any(enabled(:commas)) .or. size(tokens%stmt) <= 1) return
        text=>tokens%text
        lo=>tokens%lo
        hi=>tokens%hi
        hash=>tokens%hash
        stmt=>tokens%stmt
        source_hi=>tokens%source_hi
        call analysis_tokens(idx,tokens,v)
        unknown_macros=.false.
        if (.not.idx%view%configured) call raw_definitions()
        next=1
        allocate(stack(0:maxval(stmt(2:)-stmt(:size(stmt)-1))))
        nt=stmt(size(stmt))
        ! Keep exact-length views of three successive folded spellings.
        ! Rotating the slots avoids reallocating strings for each token.
        allocate(character(maxval(hi(:nt)-lo(:nt))) :: window(3))
        extra=size(stmt)-1
        scope=0
        if (enabled(commas)) then
            call names%init(extra+count(v%units%keyword==0))
            allocate(scratch(maxval(v%stmt(2:)-v%stmt(:extra))))
        end if
        do s = 1,size(stmt)-1
            first = stmt(s)+1
            last = stmt(s+1)
            head=classify_head(text,lo,hi,hash,first,last)
            position=v%stmt(s)+1
            finish=v%stmt(s+1)
            expanded=idx%view%expanded_statement(s,next)
            if (expanded) then
                semantic=classify_head(v%text,v%lo,v%hi,v%hash,position,finish)
            else
                semantic=head
                semantic%code=head%code+(position-first)
            end if
            call cursor%advance(v%units,s)
            header=.false.
            if (cursor%opening>0) header=v%units(cursor%opening)%keyword/=0
            if (enabled(commas)) then
                if (header) then
                    call names%enter(scope,s)
                else if (cursor%opening>0) then
                    ! Match classify's scope ids for headerless programs.
                    extra=extra+1
                    call names%enter(scope,extra)
                end if
                if (cursor%closing) call names%leave(scope)
                if (.not.header) then
                    if (semantic%scope_delta>0) call names%enter(scope,s)
                    if (semantic%scope_delta<0) call names%leave(scope)
                end if
            end if
            code=head%code
            if (code > last) cycle
            if (head%keyword=='format'.or.head%keyword=='data') cycle
            loop = head%keyword == 'do'
            decl_candidate = v%candidate(s) /= 0 .and. .not.semantic%assignment
            prefix = tokens%candidate(s)/=0.and..not.head%assignment
            if (decl_candidate.and..not.header.and.semantic%scope_delta==0.and.enabled(commas)) then
                call names%declare(v%text,v%lo,v%hi,v%hash,semantic%code,finish,scope,s,scratch)
            end if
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
                if (j==head%first_group_end+1.and.head%keyword=='if'.and.word=='call') call_stmt=.true.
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
                            ! These spellings can name functions in expressions.
                            ! Only the statement's own control group is syntax.
                            if (j-1==code.and..not.head%assignment) argument=.false.
                            if (prior=='if'.and.before=='else'.and.j-2==code) argument=.false.
                            if (prior=='while'.and.loop.and.depth==0) argument=.false.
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
                    stack(depth+1)%protected=stack(depth)%protected.or.unknown_macros
                    if (raw_macros%used>0.and.j>code) then
                        if (raw_macros%lookup(prior)>0) stack(depth+1)%protected=.true.
                    end if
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
        ! Raw mode sees all branches. Keep the union of possible macro
        ! names, including aliases. An unread include can define any name.
        subroutine raw_definitions()
            integer :: i,a,b,p,n
            character(:), allocatable :: line
            do i=1,idx%lexemes
                if (idx%kinds(i)/=directive) cycle
                a=1
                if (i>1) a=idx%ends(i-1)+1
                b=idx%ends(i)
                line=transfer(text(a:b),repeat(' ',b-a+1))
                p=verify(line,'#'//whitespace)
                if (p==0) cycle
                n=identifier(line(p:))
                select case(line(p:p+n-1))
                case('include','include_next')
                    unknown_macros=.true.
                    return
                case('define')
                    line=line(p+n:)
                    p=verify(line,whitespace)
                    if (p==0) cycle
                    n=identifier(line(p:))
                    if (n==0) then
                        unknown_macros=.true.
                        return
                    end if
                    call raw_macros%define(lower(line(p:p+n-1)),'')
                end select
            end do
        end subroutine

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

        logical function function_group(t) result(found)
            integer, intent(in) :: t
            integer :: k,status
            type(binding_result) :: answer
            type(occurrence_set) :: hits
            ! Heuristics apply only to ordinary source names. Macro
            ! arguments may disappear, repeat or acquire different roles.
            found = t > code .or. intrinsic_name(prior)
            select case(prior)
            case ('read','write','open','close','inquire','backspace','rewind','endfile','flush','wait', &
                  'nullify','case','type','operator','assignment','result','bind', &
                  'associate','do','else','elseif','forall','if','select','where','while')
                ! A keyword spelling can also be a resolved function in an expression.
                found=.false.
            end select
            if (expanded) then
                call idx%view%occurrences(s,lo(t),source_hi(t),hits)
                if (hits%expanded.or.size(hits%tokens)/=1) then
                    call linked%project_binding(hits,answer,status)
                    found=status==projected.and.answer%callable()
                    return
                end if
                k=hits%tokens(1)
            else
                k=t+(position-first)
            end if
            answer=names%lookup(v%text,v%lo,v%hi,v%hash,k,scope,.true.,linked)
            if (answer%kind/=unbound.and.answer%kind/=opaque_binding) found=answer%callable()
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
            a = source_hi(t)
            b = lo(t+1)
            ! Without macro history an apparent argument list may be
            ! stringified. With history, protect just opaque invocations.
            if (stack(depth)%protected) return
            if (text(b+1)==achar(92)) return
            if (expanded) then
                do p=next,idx%view%count
                    associate(site=>idx%view%expansions(p))
                        if (site%left>=a) exit
                        if (site%opaque.and.a<site%right) return
                    end associate
                end do
            end if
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
            if (changes%count>0) then
                if (changes%items(changes%count)%first==a) then
                    if (len(changes%items(changes%count)%replacement)/=len(replacement)) then
                        ok = .false.
                    end if
                    return
                end if
            end if
            call changes%append(a,b,replacement,rule)
        end subroutine
    end subroutine
end module
