! Whitespace rules which need the original lexer, including comment and
! directive boundaries that are absent from the logical statement stream.
module physical_layout
    use bulk_scanner, only: newline, space_gap, signature, comment, directive, continuation_mark, code_token, inactive_bit
    use format_rules, only: policy, expand_tabs, comment_indent, cpp_indent, amp_gap, procedure_blanks, &
        block_blanks, indentation, blank_lines, trailing
    use source_edits, only: edit_batch
    use format_rules, only: declaration_blank, continuation_indent, declaration_separator
    use frontend, only: source_index, token_view
    use declarations, only: spelling
    implicit none
    private
    public :: physical_edits
contains
    subroutine physical_edits(opts,text,v,idx,protected,changes)
        type(policy), intent(in) :: opts
        character, intent(in) :: text(:)
        type(token_view), intent(in) :: v
        type(source_index), intent(in) :: idx
        logical, intent(in) :: protected(:)
        type(edit_batch), intent(inout) :: changes
        type(edit_batch) :: extra,gaps
        integer :: i,j,k,a,b,left,row,col,width,kind,prior,target,pending,p,first,lead,rule,s,t,u
        integer, allocatable :: starts(:),marks(:)
        logical :: owned
        character(:), allocatable :: word,eol
        if (.not.any(opts%enabled(expand_tabs:block_blanks)).and..not.opts%enabled(declaration_blank)) return
        allocate(starts(size(protected)),marks(size(protected)))
        pending=0
        row=1
        left=0
        a=0
        k=1
        prior=-1
        col=0
        do i=1,idx%lexemes
            b=idx%ends(i)
            kind=ibclr(idx%kinds(i),trailz(inactive_bit))
            if (kind==newline.or.kind==signature) then
                if (kind==newline) row=row+1
                left=b
                col=0
                prior=-1
                a=b
                cycle
            end if
            if (protected(row)) then
                pending=0
                a=b
                cycle
            end if
            do while(k<=changes%count)
                if (changes%items(k)%last>left) exit
                if (changes%items(k)%first==left) exit
                k=k+1
            end do
            if (prior==-1.and.kind/=space_gap) then
                first=a
                if (kind==directive) then
                    pending=0
                    do while(first<b)
                        if (text(first+1)/=' '.and.text(first+1)/=achar(9)) exit
                        first=first+1
                    end do
                    if (opts%enabled(cpp_indent).and.first>left) call extra%append(left,first,'',cpp_indent)
                else if (kind==comment.and.opts%enabled(comment_indent)) then
                    if (a+1==b.or.text(min(a+2,b))/='$') then
                        pending=pending+1
                        starts(pending)=left
                        marks(pending)=a
                    end if
                else if (kind==code_token.and.pending>0) then
                    target=a-left
                    if (k<=changes%count) then
                        associate(e=>changes%items(k))
                            if ((e%tag==indentation.or.e%tag==continuation_indent).and.e%first==left.and.opts%fix(e%tag)) &
                                target=len(e%replacement)
                        end associate
                    end if
                    do j=1,pending
                        if (marks(j)-starts(j)==target) cycle
                        call extra%append(starts(j),marks(j),repeat(' ',target),comment_indent)
                    end do
                    pending=0
                else
                    pending=0
                end if
            end if
            if (kind==space_gap) then
                width=col
                do j=a+1,b
                    if (text(j)==achar(9)) then
                        width=width+opts%tab_width-mod(width,opts%tab_width)
                    else
                        width=width+1
                    end if
                end do
                owned=.false.
                do j=k,changes%count
                    associate(e=>changes%items(j))
                        if (e%first>=b) exit
                        if (e%last>a) owned=.true.
                    end associate
                end do
                if (i<idx%lexemes) then
                    j=ibclr(idx%kinds(i+1),trailz(inactive_bit))
                else
                    j=newline
                end if
                if (j==newline.and.opts%enabled(trailing).and.opts%fix(trailing)) owned=.true.
                if (a==left.and.j==comment.and.opts%enabled(comment_indent)) owned=.true.
                if (a==left.and.j==directive.and.opts%enabled(cpp_indent)) owned=.true.
                if (j==newline.and.opts%enabled(blank_lines).and.a==left) owned=.true.
                if (.not.owned.and.j==continuation_mark.and.prior==code_token.and.opts%enabled(amp_gap)) then
                    if (b-a/=1.or.text(b)/=' ') call extra%append(a,b,' ',amp_gap)
                else if (.not.owned.and.opts%enabled(expand_tabs).and.any(text(a+1:b)==achar(9))) then
                    call extra%append(a,b,repeat(' ',width-col),expand_tabs)
                end if
                col=width
            else
                prior=kind
                col=col+b-a-count(iand(iachar(text(a+1:b)),192)==128)
            end if
            a=b
        end do
        call changes%combine(extra)
        if (.not.any(opts%enabled(procedure_blanks:block_blanks)).and..not.opts%enabled(declaration_blank)) return
        if (opts%enabled(blank_lines).and.opts%max_blank_lines==0) return
        k=1
        do s=1,size(v%stmt)-2
            t=v%stmt(s)+1
            u=v%stmt(s+1)
            if (t>u) cycle
            word=spelling(v%text,v%lo,v%hi,t)
            if (word=='end'.and.t<u) word='end'//trim(spelling(v%text,v%lo,v%hi,t+1))
            select case(word)
            case('endfunction','endsubroutine','contains')
                rule=procedure_blanks
            case('endif','enddo','endselect','endblock','endassociate','endwhere')
                rule=block_blanks
            case default
                if (.not.opts%enabled(declaration_blank).or.v%candidate(s)==0.or.v%candidate(s+1)/=0) cycle
                if (.not.any(text(v%lo(t)+1:v%source_hi(u))==':')) then
                    do while(k<=changes%count)
                        if (changes%items(k)%first>=v%source_hi(t)) exit
                        k=k+1
                    end do
                    if (k>changes%count) cycle
                    if (changes%items(k)%first/=v%source_hi(t).or.changes%items(k)%tag/=declaration_separator &
                        .or..not.opts%fix(declaration_separator)) cycle
                end if
                rule=declaration_blank
            end select
            if (.not.opts%enabled(rule)) cycle
            if (t<u) then
                if (spelling(v%text,v%lo,v%hi,t+1)=='=') cycle
            end if
            word=spelling(v%text,v%lo,v%hi,u+1)
            if (rule==declaration_blank) then
                select case(word)
                case('if','do','select','call','print','read','write','allocate','deallocate','return','where','block')
                case default
                    if (u+2>v%stmt(s+2)) cycle
                    if (spelling(v%text,v%lo,v%hi,u+2)/='=') cycle
                end select
            end if
            if (index(word,'end')==1.or.index(word,'else')==1.or.word=='case') cycle
            a=v%source_hi(u)
            b=v%lo(u+1)
            p=a+1
            do while(p<=b)
                if (text(p)/=' '.and.text(p)/=achar(9)) exit
                p=p+1
            end do
            if (p>b) cycle
            if (text(p)/=achar(10).and.text(p)/=achar(13)) cycle
            lead=p
            if (text(p)==achar(13).and.p<b) then
                if (text(p+1)==achar(10)) lead=p+1
            end if
            if (any(text(lead+1:b)/=' '.and.text(lead+1:b)/=achar(9))) cycle
            eol=transfer(text(p:lead),repeat(' ',lead-p+1))
            call gaps%append(lead,lead,eol,rule)
        end do
        call gaps%combine(changes)
        call move_alloc(gaps%items,changes%items)
        changes%count=gaps%count
    end subroutine
end module
