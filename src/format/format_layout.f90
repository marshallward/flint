! Optional layout rules operate on single physical statements. A blank
! line, directive, continuation or second statement always ends a group.
module format_layout
    use format_rules, only: policy, align_declarations, align_assignments, align_comments
    use format_rules, only: split_calls, indentation, split_statements
    use bulk_scanner, only: directive
    use frontend, only: source_index, token_view
    use source_edits, only: edit_batch
    use syntax, only: classify_head, statement_head
    use declarations, only: spelling
    implicit none
    private
    public :: propose_layout
    type row
        integer :: start=0, finish=0, code=0, comment=0, mark=0, rule=0
        logical :: call_stmt=.false.
        integer :: prefix=0
        logical :: separated=.false.,break_after=.false.
    end type
contains
    subroutine propose_layout(opts,text,v,idx,changes)
        type(policy), intent(in) :: opts
        character, intent(in) :: text(:)
        type(token_view), intent(in) :: v
        type(source_index), intent(in) :: idx
        type(edit_batch), intent(inout) :: changes
        type(row), allocatable :: rows(:)
        type(statement_head) :: head
        integer :: s,t,a,b,left,right,first,last,depth,next,kept,k
        character(16) :: word
        if (.not.any(opts%enabled(align_declarations:align_comments)).and..not.opts%enabled(split_calls)) return
        allocate(rows(size(v%stmt)-1))
        ! A semicolon scheduled for removal is already a row boundary for
        ! alignment. Its replacement supplies the new row's indentation.
        if (opts%fix(split_statements)) then
            k=1
            do s=2,size(rows)
                do while(k<=changes%count)
                    associate(e=>changes%items(k))
                        if (e%first>=v%lo(v%stmt(s)+1)) exit
                        if (e%tag==split_statements.and.e%last==v%lo(v%stmt(s)+1)) then
                            rows(s-1)%break_after=.true.
                            rows(s)%separated=.true.
                            rows(s)%prefix=len(e%replacement)-len_trim(e%replacement)
                        end if
                    end associate
                    k=k+1
                end do
            end do
        end if
        next=1
        do s=1,size(rows)
            first=v%stmt(s)+1
            last=v%stmt(s+1)
            if (first>last) cycle
            if (idx%view%expanded_statement(s,next)) cycle
            left=v%lo(first)
            right=v%source_hi(last)
            if (any(text(left+1:right)==achar(10).or.text(left+1:right)==achar(13))) cycle
            a=left
            do while(a>0)
                if (text(a)/=' ') exit
                a=a-1
            end do
            if (rows(s)%separated) then
                a=left
            else if (a>0) then
                if (text(a)/=achar(10).and.text(a)/=achar(13)) cycle
            end if
            b=right
            do while(b<size(text).and..not.rows(s)%break_after)
                if (text(b+1)/=' ') exit
                b=b+1
            end do
            if (b<size(text).and..not.rows(s)%break_after) then
                if (text(b+1)=='!') then
                    rows(s)%comment=b
                else if (text(b+1)/=achar(10).and.text(b+1)/=achar(13)) then
                    cycle
                end if
            end if
            do while(b<size(text).and..not.rows(s)%break_after)
                if (text(b+1)==achar(10).or.text(b+1)==achar(13)) exit
                b=b+1
            end do
            if (any(text(a+1:right)==achar(9)).or.any(iachar(text(a+1:right))>127)) cycle
            head=classify_head(v%text,v%lo,v%hi,v%hash,first,last)
            if (head%code/=first) cycle
            rows(s)%start=a+1
            rows(s)%finish=b
            rows(s)%code=right
            rows(s)%call_stmt=head%keyword=='call'
            depth=0
            do t=first,last
                word=spelling(v%text,v%lo,v%hi,t)
                select case(word)
                case('(','[','(/')
                    depth=depth+1
                case(')',']','/)')
                    depth=depth-1
                case('::','=','=>')
                    if (depth/=0) cycle
                    if (word=='::'.and.v%candidate(s)/=0) rows(s)%rule=align_declarations
                    if (word/='::'.and.head%assignment) rows(s)%rule=align_assignments
                    rows(s)%mark=v%lo(t)
                    exit
                end select
            end do
        end do
        if (opts%enabled(split_calls).and..not.idx%view%configured.and. &
            .not.any(idx%kinds(:idx%lexemes)==directive)) call wrap_calls()
        do t=align_declarations,align_comments
            if (opts%enabled(t)) call align(t)
        end do
        ! A strict spacing proposal may have been restored to its original
        ! width by alignment. Such a gap must not trigger a second write.
        kept=0
        do t=1,changes%count
            associate(e=>changes%items(t))
                if (e%last-e%first==len(e%replacement)) then
                    if (all(text(e%first+1:e%last)==' ').and.len_trim(e%replacement)==0) cycle
                end if
                kept=kept+1
                if (kept/=t) changes%items(kept)=e
            end associate
        end do
        changes%count=kept
    contains
        ! Replace only gaps after outer argument separators. Measure the
        ! planned spelling so spacing and indentation need no second pass.
        subroutine wrap_calls()
            type(edit_batch) :: extra
            integer :: i,j,k,p,q,d,n,base,width,part,offset,at,prior(255),cuts(255)
            character(:), allocatable :: eol,replacement
            k=1
            calls: do i=1,size(rows)
                if (.not.rows(i)%call_stmt) cycle
                associate(r=>rows(i))
                    p=v%stmt(i)+1
                    q=v%stmt(i+1)
                    base=v%lo(p)-r%start+1+r%prefix
                    width=r%code-r%start+1+r%prefix
                    do while(k<=changes%count)
                        if (changes%items(k)%first>=r%start-1) exit
                        k=k+1
                    end do
                    do j=k,changes%count
                        associate(e=>changes%items(j))
                            if (e%first>=r%code) exit
                            if (.not.opts%fix(e%tag)) cycle
                            width=width+len(e%replacement)-(e%last-e%first)
                            if (e%tag==indentation) base=len(e%replacement)
                        end associate
                    end do
                    if (width<=opts%call_width.or.base>132-opts%continuation) cycle
                    n=0
                    d=0
                    do j=p,q
                        select case(spelling(v%text,v%lo,v%hi,j))
                        case('(','[','(/')
                            d=d+1
                        case(')',']','/)')
                            d=d-1
                        case(',')
                            if (d/=1) cycle
                            if (n==size(cuts).or.j==q) cycle calls
                            n=n+1
                            cuts(n)=j
                        end select
                    end do
                    if (n==0.or.d/=0) cycle
                    prior=0
                    offset=r%start-1
                    part=0
                    do j=1,n+1
                        at=r%code
                        if (j<=n) at=v%source_hi(cuts(j))
                        part=part+at-offset
                        do while(k<=changes%count)
                            associate(e=>changes%items(k))
                                if (e%first>at) exit
                                if (e%first==at) then
                                    if (j<=n) prior(j)=k
                                else if (opts%fix(e%tag)) then
                                    part=part+len(e%replacement)-(e%last-e%first)
                                end if
                            end associate
                            k=k+1
                        end do
                        if (part+merge(2,0,j<=n)>opts%call_width) cycle calls
                        if (j<=n) offset=v%lo(cuts(j)+1)
                        part=base+opts%continuation
                    end do
                    eol=achar(10)
                    if (r%finish<size(text)) then
                        if (text(r%finish+1)==achar(13)) then
                            eol=achar(13)
                            if (r%finish+1<size(text)) then
                                if (text(r%finish+2)==achar(10)) eol=eol//achar(10)
                            end if
                        end if
                    else if (r%start>2) then
                        if (text(r%start-2)==achar(13)) eol=achar(13)//achar(10)
                    end if
                    replacement=' &'//eol//repeat(' ',base+opts%continuation)
                    do j=1,n
                        if (prior(j)>0.and.(opts%fix(split_calls).or..not.(opts%diff.or.opts%write_file))) then
                            changes%items(prior(j))%replacement=replacement
                            changes%items(prior(j))%tag=split_calls
                        else
                            call extra%append(v%source_hi(cuts(j)),v%lo(cuts(j)+1),replacement,split_calls)
                        end if
                    end do
                    if (opts%fix(split_calls)) r%start=0
                end associate
            end do calls
            call changes%combine(extra)
        end subroutine

        logical function eligible(i,rule)
            integer, intent(in) :: i,rule
            eligible=rows(i)%start>0.and.merge(rows(i)%comment>0,rows(i)%rule==rule,rule==align_comments)
        end function

        subroutine align(rule)
            integer, intent(in) :: rule
            type(edit_batch) :: extra
            integer :: i,j,k,p,q,m,goal,gap,delta,delta_code
            integer, allocatable :: ends(:),marks(:),columns(:),lengths(:),codes(:),prior(:)
            logical :: fits
            m=size(rows)
            allocate(ends(m),marks(m),columns(m),lengths(m),codes(m),prior(m),source=0)
            k=1
            do i=1,m
                if (.not.eligible(i,rule)) cycle
                associate(r=>rows(i))
                    marks(i)=merge(r%comment,r%mark,rule==align_comments)
                    p=marks(i)
                    do while(p>=r%start)
                        if (text(p)/=' ') exit
                        p=p-1
                    end do
                    ends(i)=p
                    columns(i)=p-r%start+1+r%prefix
                    lengths(i)=r%finish-r%start+1+r%prefix
                    codes(i)=r%code-r%start+1+r%prefix
                    do while(k<=changes%count)
                        associate(e=>changes%items(k))
                            if (e%first>=r%finish) exit
                            if (e%first>=r%start-1.and.(opts%fix(e%tag).or..not.(opts%diff.or.opts%write_file))) then
                                delta=len(e%replacement)-(e%last-e%first)
                                if (e%first==p.and.e%last==marks(i)) then
                                    prior(i)=k
                                else
                                    if (e%first<p) columns(i)=columns(i)+delta
                                    if (e%first<r%code) codes(i)=codes(i)+delta
                                    lengths(i)=lengths(i)+delta
                                end if
                            end if
                        end associate
                        k=k+1
                    end do
                end associate
            end do
            i=1
            do while(i<=m)
                if (.not.eligible(i,rule)) then
                    i=i+1
                    cycle
                end if
                j=i
                do while(j<m)
                    if (.not.eligible(j+1,rule)) exit
                    if (.not.rows(j)%break_after) then
                        q=rows(j)%finish+1
                        if (text(q)==achar(13).and.text(q+1)==achar(10)) q=q+1
                        if (q+1/=rows(j+1)%start) exit
                    end if
                    j=j+1
                end do
                goal=maxval(columns(i:j))+1
                fits=j>i
                do p=i,j
                    delta=goal-columns(p)-(marks(p)-ends(p))
                    delta_code=merge(0,delta,rule==align_comments)
                    if (codes(p)+delta_code>132.or.lengths(p)+delta>512) fits=.false.
                end do
                if (fits) then
                    do p=i,j
                        gap=goal-columns(p)
                        if (prior(p)>0.and.(opts%fix(rule).or..not.(opts%diff.or.opts%write_file))) then
                            if (len(changes%items(prior(p))%replacement)/=gap) changes%items(prior(p))%tag=rule
                            changes%items(prior(p))%replacement=repeat(' ',gap)
                        else if (gap/=marks(p)-ends(p)) then
                            call extra%append(ends(p),marks(p),repeat(' ',gap),rule)
                        end if
                    end do
                end if
                i=j+1
            end do
            call changes%combine(extra)
        end subroutine
    end subroutine
end module
