module formatting
    use format_rules, only: policy, rules, assignment, operators, commas, indentation, addition
    use format_rules, only: trailing, statement_length, line_length, mixed_indent, statement_tabs
    use format_rules, only: declaration_gap, pointer_gap, comma_gap, control_gap, component_gap, power_gap, concat_gap
    use format_rules, only: keyword_case, symbolic_relations
    use format_rules, only: paren_gap, array_gap, slice_gap, logical_gap, named_gap
    use format_rules, only: logical_case, intrinsic_case, identifier_case
    use format_rules, only: compound_keywords, explicit_end, declaration_separator
    use declarations, only: spelling
    use bulk_scanner, only: fold_span, directive, lower
    use conditions, only: environment, identifier, whitespace
    use symbols, only: local_names
    use binding_maps, only: binding_result, binding_map, unbound, opaque_binding, projected
    use binding_maps, only: intrinsic_binding, data_binding
    use statement_heads, only: keyword_kind
    use flint_statements, only: stmt_other
    use semantic_views, only: occurrence_set
    use syntax, only: intrinsic_name, unit_cursor, statement_head, classify_head
    use frontend, only: source_index, token_view, analysis_tokens
    use source_edits, only: edit_batch
    implicit none
    private
    public :: policy, rules, propose_spacing
    public :: assignment, operators, commas, indentation, addition
    public :: trailing, statement_length, line_length, mixed_indent, statement_tabs
    type group
        logical :: callable, compact, generic, arguments
        logical :: protected=.false.
    end type
contains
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
        type(edit_batch) :: relations,casing
        character(:), allocatable, target :: window(:)
        character(:), pointer :: word,prior,before
        integer :: s,first,last,j,depth,code,scope,nt,extra,position,finish,next,closing
        integer, allocatable :: scratch(:)
        type(local_names) :: names
        type(statement_head) :: head,semantic
        type(unit_cursor) :: cursor
        logical :: header,decl_candidate,expanded,unknown_macros,bind
        type(environment) :: raw_macros

        ok=linked%valid_for(idx%view)
        if (.not.ok) return
        enabled = opts%enabled
        if (.not.any(enabled(:commas)).and..not.any(enabled(declaration_gap:keyword_case)) &
            .and..not.enabled(symbolic_relations).and..not.any(enabled(paren_gap:declaration_separator))) return
        if (size(tokens%stmt)<=1) return
        text=>tokens%text
        lo=>tokens%lo
        hi=>tokens%hi
        hash=>tokens%hash
        stmt=>tokens%stmt
        source_hi=>tokens%source_hi
        call analysis_tokens(idx,tokens,v)
        unknown_macros=.false.
        if (.not.idx%view%configured) call raw_definitions()
        ! Changing case can introduce a case-sensitive macro reference.
        if (idx%view%configured.or.unknown_macros.or.raw_macros%used>0) then
            enabled(keyword_case)=.false.
            enabled(symbolic_relations)=.false.
            enabled(logical_case:declaration_separator)=.false.
        end if
        bind=enabled(commas).or.any(enabled(intrinsic_case:identifier_case))
        next=1
        allocate(stack(0:maxval(stmt(2:)-stmt(:size(stmt)-1))))
        nt=stmt(size(stmt))
        ! Keep exact-length views of three successive folded spellings.
        ! Rotating the slots avoids reallocating strings for each token.
        allocate(character(maxval(hi(:nt)-lo(:nt))) :: window(3))
        extra=size(stmt)-1
        scope=0
        if (bind) then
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
            closing=cursor%current
            call cursor%advance(v%units,s)
            header=.false.
            if (cursor%opening>0) header=v%units(cursor%opening)%keyword/=0
            if (bind) then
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
            if (.not.head%assignment) then
                if (enabled(keyword_case)) call capitalize()
                if (any(enabled(compound_keywords:declaration_separator))) call normalize_head()
            end if
            if (head%keyword=='format'.or.head%keyword=='data') cycle
            loop = head%keyword == 'do'
            decl_candidate = v%candidate(s) /= 0 .and. .not.semantic%assignment
            prefix = tokens%candidate(s)/=0.and..not.head%assignment
            if (decl_candidate.and..not.header.and.semantic%scope_delta==0.and.bind) then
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
                if (any(enabled(logical_case:identifier_case)).or.enabled(keyword_case)) call token_case()
                if (enabled(symbolic_relations).and..not.stack(depth)%generic) call normalize_relation()
                op = .false.
                if (j==head%first_group_end+1.and.head%keyword=='if'.and.word=='call') call_stmt=.true.
                select case(word)
                case ('::')
                    if (depth==0) call boundary(declaration_gap)
                    if (depth>0.and.stack(depth)%arguments) call slice()
                    prefix = .false.
                case (':')
                    if (depth>0) call slice()
                case ('.and.','.or.','.eqv.','.neqv.','.not.')
                    op=.true.
                    if (.not.stack(depth)%generic.and..not.prefix) then
                        if (enabled(logical_gap)) then
                            if (word/='.not.') call side(j-1,logical_gap)
                            call side(j,logical_gap)
                        else if (word=='.not.') then
                            call gap(j,operators,' ')
                        else
                            call around(operators,' ')
                        end if
                    end if
                case ('%')
                    call boundary(component_gap)
                case ('**')
                    if (.not.stack(depth)%generic) call boundary(power_gap)
                case ('//')
                    if (.not.stack(depth)%generic) call boundary(concat_gap)
                case ('=>')
                    op=.true.
                    if (enabled(pointer_gap)) then
                        call boundary(pointer_gap)
                    else if (.not.prefix.and..not.stack(depth)%generic) then
                        call around(operators,' ')
                    end if
                case ('(','[','(/','{')
                    if (word=='('.and..not.head%assignment.and.enabled(control_gap)) then
                        if (j==code+1) then
                            select case(prior)
                            case('if','where','forall','elseif','associate','selectcase','selecttype','selectrank')
                                call boundary(control_gap,before_only=.true.)
                            end select
                        else if (j==code+2) then
                            if ((loop.and.(prior=='while'.or.prior=='concurrent')).or. &
                                (head%keyword=='select'.and.(prior=='case'.or.prior=='type'.or.prior=='rank')).or. &
                                (head%keyword=='else'.and.prior=='if')) call boundary(control_gap,before_only=.true.)
                        end if
                    end if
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
                    if (j<last.and.word/='{') then
                        select case(spelling(text,lo,hi,j+1))
                        case(')',']','/)','/','//')
                        case default
                            call side(j,merge(paren_gap,array_gap,word=='('))
                        end select
                    end if
                case (')',']','/)', '}')
                    if (word/='}') then
                        select case(prior)
                        case('(','[','(/','/','//')
                        case default
                            call side(j-1,merge(paren_gap,array_gap,word==')'))
                        end select
                    end if
                    depth = max(0,depth-1)
                case ('=')
                    if (stack(depth)%generic) then
                        ! The equals sign in ASSIGNMENT(=) is part of its name.
                    else if ((loop .and. depth == 0) .or. &
                        (depth > 0 .and. before == ',' .and. .not. stack(depth)%arguments)) then
                        if (opts%controls) call around(assignment,'')
                    else if (depth > 0 .and. j > code) then
                        if (hash(j-1)/=0) then
                            if (enabled(named_gap).and.stack(depth)%arguments) then
                                call boundary(named_gap)
                            else
                                call around(assignment,'')
                            end if
                        end if
                    else
                        call around(assignment,' ')
                    end if
                case (',')
                    if (enabled(comma_gap)) then
                        call gap(j-1,comma_gap,'')
                        if (opts%compact(comma_gap)) then
                            call gap(j,comma_gap,'')
                        else
                            call gap(j,comma_gap,' ')
                        end if
                    else if (loop .and. opts%controls .and. depth == 0) then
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
                    case ('<','>','<=','>=','==','/=')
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
        call changes%combine(relations)
        call changes%combine(casing)
    contains
        subroutine normalize_head()
            integer :: k,n,at
            character(:), allocatable :: replacement,unit_kind
            if (source_hi(code)/=hi(code)) return
            at=source_hi(code)
            if (enabled(declaration_separator).and.code<last.and..not.header.and.tokens%candidate(s)/=0) then
                select case(head%keyword)
                case('integer','real','logical','complex','character')
                    if (hash(code+1)/=0.and.head%second/='function'.and.head%second/='subroutine') then
                        if (all(text(at+1:lo(code+1))==' ')) then
                            if (code+1==last) then
                                call relations%append(at,lo(code+1),' :: ',declaration_separator)
                            else
                                select case(spelling(text,lo,hi,code+2))
                                case('(',',','[')
                                    call relations%append(at,lo(code+1),' :: ',declaration_separator)
                                end select
                            end if
                        end if
                    end if
                end select
            end if
            if (enabled(explicit_end).and.cursor%closing.and.closing>0.and.head%keyword=='end'.and.code==last) then
                k=v%units(closing)%keyword
                n=v%units(closing)%name
                if (k==0.or.n==0.or.n>nt) return
                unit_kind=trim(spelling(text,lo,hi,k))
                select case(unit_kind)
                case('function','subroutine','program','module','submodule')
                    if (source_hi(n)/=hi(n).or.hash(n)==0) return
                    if (enabled(keyword_case).and.opts%fix(keyword_case).and.opts%uppercase(keyword_case)) then
                        do k=1,len(unit_kind)
                            unit_kind(k:k)=achar(iachar(unit_kind(k:k))-32)
                        end do
                    end if
                    replacement=' '//unit_kind//' '//transfer(text(lo(n)+1:hi(n)),repeat(' ',hi(n)-lo(n)))
                    call relations%append(at,at,replacement,explicit_end)
                end select
            end if
            if (.not.enabled(compound_keywords)) return
            select case(head%keyword)
            case('endif','enddo','endselect','endwhere','endforall','endblock','endassociate','endinterface', &
                 'endtype','endfunction','endsubroutine','endprogram','endmodule','endsubmodule','endcritical')
                k=3
            case('elseif','elsewhere')
                k=4
            case('selectcase','selecttype','selectrank','doubleprecision')
                k=6
            case default
                return
            end select
            replacement=transfer(text(lo(code)+1:at),repeat(' ',at-lo(code)))
            if (casing%count>0) then
                if (casing%items(casing%count)%first==lo(code)) then
                    if (.not.opts%fix(compound_keywords)) return
                    if (opts%fix(keyword_case)) replacement=casing%items(casing%count)%replacement
                    casing%count=casing%count-1
                end if
            end if
            call relations%append(lo(code),at,replacement(:k)//' '//replacement(k+1:),compound_keywords)
        end subroutine

        subroutine side(t,rule)
            integer, intent(in) :: t,rule
            if (.not.enabled(rule)) return
            call gap(t,rule,repeat(' ',merge(0,1,opts%compact(rule))))
        end subroutine

        subroutine slice()
            if (.not.enabled(slice_gap).or.j==last) return
            select case(prior)
            case('(',',',':','::','[')
            case default
                call side(j-1,slice_gap)
            end select
            select case(spelling(text,lo,hi,j+1))
            case(')',',',':','::',']')
            case default
                call side(j,slice_gap)
            end select
        end subroutine

        subroutine normalize_relation()
            character(2) :: symbol
            if (source_hi(j)-lo(j)/=4.or.j==code.or.j==last) return
            select case(word)
            case('.eq.')
                symbol='=='
            case('.ne.')
                symbol='/='
            case('.lt.')
                symbol='<'
            case('.le.')
                symbol='<='
            case('.gt.')
                symbol='>'
            case('.ge.')
                symbol='>='
            case default
                return
            end select
            call relations%append(lo(j),source_hi(j),trim(symbol),symbolic_relations)
        end subroutine

        subroutine capitalize()
            select case(head%keyword)
            case('program','module','submodule','subroutine','function','contains','use','implicit','double', &
                 'integer','real','complex','logical','character','type','class','interface','procedure', &
                 'doubleprecision','selectcase','selecttype','selectrank','endwhere','endforall','endblock', &
                 'endassociate','endinterface','endsubmodule','endcritical','elsewhere', &
                 'call','return','stop','do','if','elseif','else','where','forall','select','case', &
                 'block','associate','allocate','deallocate','cycle','exit','print','read','write', &
                 'end','endif','enddo','endselect','endtype','endfunction','endsubroutine','endmodule','endprogram')
                call recase(code,keyword_case)
            case default
                if (keyword_kind(head%keyword)/=stmt_other) call recase(code,keyword_case)
            end select
        end subroutine

        subroutine token_case()
            type(binding_result) :: answer
            logical :: keyword
            if (word=='.true.'.or.word=='.false.') then
                if (enabled(logical_case)) call recase(j,logical_case)
                return
            end if
            if (hash(j)==0.or.prior=='%') return
            if (.not.head%assignment) then
                if (j==code) return
                keyword=.false.
                if (j==code+1) then
                    select case(head%keyword)
                    case('end')
                        keyword=keyword_kind(word)/=stmt_other.or.word=='if'.or.word=='do'.or.word=='select'
                    case('implicit')
                        keyword=word=='none'
                    case('else')
                        keyword=word=='if'.or.word=='where'
                    case('select')
                        keyword=word=='case'.or.word=='type'.or.word=='rank'
                    case('do')
                        keyword=word=='while'.or.word=='concurrent'
                    case('double')
                        keyword=word=='precision'.or.word=='complex'
                    end select
                end if
                if (word=='then'.and.j==last.and.prior==')') keyword=head%keyword=='if'.or.head%keyword=='elseif'
                if (header) keyword=keyword.or.j==v%units(cursor%opening)%keyword
                if (keyword) then
                    if (enabled(keyword_case)) call recase(j,keyword_case)
                    return
                end if
            end if
            if (.not.any(enabled(intrinsic_case:identifier_case))) return
            if (head%keyword=='use') return
            answer=names%lookup(v%text,v%lo,v%hi,v%hash,j+position-first,scope,.true.,linked)
            if (answer%kind==data_binding) then
                if (enabled(identifier_case)) call recase(j,identifier_case)
            else if (enabled(intrinsic_case).and.j<last.and..not.header) then
                if (answer%kind/=intrinsic_binding.and.answer%kind/=unbound) return
                if (prior=='call'.or..not.intrinsic_name(word)) return
                if (spelling(text,lo,hi,j+1)=='(') call recase(j,intrinsic_case)
            end if
        end subroutine

        subroutine recase(t,rule)
            integer, intent(in) :: t,rule
            character(:), allocatable :: replacement
            integer :: k
            if (source_hi(t)/=hi(t)) return
            replacement=lower(transfer(text(lo(t)+1:hi(t)),repeat(' ',hi(t)-lo(t))))
            if (opts%uppercase(rule)) then
                do k=1,len(replacement)
                    if (replacement(k:k)>='a'.and.replacement(k:k)<='z') replacement(k:k)=achar(iachar(replacement(k:k))-32)
                end do
            end if
            do k=1,len(replacement)
                if (text(lo(t)+k)==replacement(k:k)) cycle
                call casing%append(lo(t),source_hi(t),replacement,rule)
                exit
            end do
        end subroutine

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

        subroutine boundary(rule,before_only)
            integer, intent(in) :: rule
            logical, optional, intent(in) :: before_only
            integer :: width
            if (.not.enabled(rule)) return
            width=merge(0,1,opts%compact(rule))
            call gap(j-1,rule,repeat(' ',width))
            if (.not.present(before_only)) call gap(j,rule,repeat(' ',width))
        end subroutine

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
