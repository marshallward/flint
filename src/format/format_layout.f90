! Optional layout rules operate on single physical statements. A blank
! line, directive, continuation or second statement always ends a group.
module format_layout
    use format_rules, only: policy, align_declarations, align_assignments, align_comments
    use frontend, only: source_index, token_view
    use source_edits, only: edit_batch
    use syntax, only: classify_head, statement_head
    use declarations, only: spelling
    implicit none
    private
    public :: propose_layout
    type row
        integer :: start=0, finish=0, code=0, comment=0, mark=0, rule=0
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
        integer :: s,t,a,b,left,right,first,last,depth,next,kept
        character(16) :: word
        if (.not.any(opts%enabled(align_declarations:align_comments))) return
        allocate(rows(size(v%stmt)-1))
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
            if (a>0) then
                if (text(a)/=achar(10).and.text(a)/=achar(13)) cycle
            end if
            b=right
            do while(b<size(text))
                if (text(b+1)/=' ') exit
                b=b+1
            end do
            if (b<size(text)) then
                if (text(b+1)=='!') then
                    rows(s)%comment=b
                else if (text(b+1)/=achar(10).and.text(b+1)/=achar(13)) then
                    cycle
                end if
            end if
            do while(b<size(text))
                if (text(b+1)==achar(10).or.text(b+1)==achar(13)) exit
                b=b+1
            end do
            if (any(text(a+1:right)==achar(9)).or.any(iachar(text(a+1:right))>127)) cycle
            head=classify_head(v%text,v%lo,v%hi,v%hash,first,last)
            if (head%code/=first) cycle
            rows(s)%start=a+1
            rows(s)%finish=b
            rows(s)%code=right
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
                    columns(i)=p-r%start+1
                    lengths(i)=r%finish-r%start+1
                    codes(i)=r%code-r%start+1
                    do while(k<=changes%count)
                        associate(e=>changes%items(k))
                            if (e%first>=r%finish) exit
                            if (e%first>=r%start-1.and.opts%fix(e%tag)) then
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
                    q=rows(j)%finish+1
                    if (text(q)==achar(13).and.text(q+1)==achar(10)) q=q+1
                    if (q+1/=rows(j+1)%start) exit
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
                        if (prior(p)>0.and.opts%fix(rule)) then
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
