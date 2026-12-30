! Optional layout rules operate on single physical statements. A blank
! line, directive, continuation or second statement always ends a group.
module format_layout
    use format_rules, only: policy, align_declarations, align_assignments, align_comments
    use format_rules, only: split_calls, indentation, split_statements
    use format_rules, only: split_declarations, split_expressions, split_arguments, align_attributes, align_initializers
    use bulk_scanner, only: directive, lower
    use format_rules, only: sort_only, sort_use, declaration_separator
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
        logical :: use_stmt=.false.
        integer :: prefix=0
        integer :: attribute=0,initializer=0,separator=0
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
        if (.not.any(opts%enabled(align_declarations:align_comments)).and..not.opts%enabled(split_calls) &
            .and..not.any(opts%enabled(split_declarations:sort_only))) return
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
        k=1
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
            rows(s)%use_stmt=head%keyword=='use'
            if (opts%enabled(declaration_separator).and.opts%fix(declaration_separator)) then
                do while(k<=changes%count)
                    if (changes%items(k)%first>=v%source_hi(first)) exit
                    k=k+1
                end do
                if (k<=changes%count) then
                    associate(e=>changes%items(k))
                        if (e%first==v%source_hi(first).and.e%tag==declaration_separator) then
                            rows(s)%rule=align_declarations
                            rows(s)%mark=e%first
                            rows(s)%separator=e%last-e%first
                        end if
                    end associate
                end if
            end if
            depth=0
            do t=first,last
                word=spelling(v%text,v%lo,v%hi,t)
                select case(word)
                case('(','[','(/')
                    depth=depth+1
                case(')',']','/)')
                    depth=depth-1
                case(',')
                    if (depth==0.and.rows(s)%rule==0.and.rows(s)%attribute==0.and.v%candidate(s)/=0) &
                        rows(s)%attribute=v%lo(t)
                case('::','=','=>')
                    if (depth/=0) cycle
                    if (rows(s)%rule==align_declarations) then
                        rows(s)%initializer=v%lo(t)
                        exit
                    end if
                    if (word=='::'.and.v%candidate(s)/=0) rows(s)%rule=align_declarations
                    if (word/='::'.and.head%assignment) rows(s)%rule=align_assignments
                    rows(s)%mark=v%lo(t)
                    if (word/='::') exit
                end select
            end do
        end do
        if (any(opts%enabled(sort_use:sort_only)).and..not.idx%view%configured.and. &
            .not.any(idx%kinds(:idx%lexemes)==directive)) call order_imports()
        if ((opts%enabled(split_calls).or.any(opts%enabled(split_declarations:split_arguments))) &
            .and..not.idx%view%configured.and..not.any(idx%kinds(:idx%lexemes)==directive)) call wrap_lines()
        if (opts%enabled(align_attributes)) call align(align_attributes)
        do t=align_declarations,align_comments
            if (t==align_comments.and.opts%enabled(align_initializers)) call align(align_initializers)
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
        ! Sort only plain names. Move the spelling, leaving comments,
        ! separators and line endings at their original byte coordinates.
        subroutine order_imports()
            type(edit_batch) :: extra
            integer :: i,j,p,q,k,m,span,delta
            integer, allocatable :: names(:)
            logical :: plain
            allocate(names(size(v%lo)))
            k=1
            m=0
            do i=1,size(rows)
                p=v%stmt(i)+1
                q=v%stmt(i+1)
                associate(r=>rows(i))
                    plain=opts%enabled(sort_use).and.r%use_stmt.and.q==p+1.and.r%comment==0 &
                        .and..not.r%separated.and..not.r%break_after
                    if (plain) then
                        ! A permutation must be applied in full. Reserve room
                        ! for any legal 63-character module name on each line.
                        span=r%finish-r%start+1-(v%hi(q)-v%lo(q))
                        do while(k<=changes%count)
                            associate(e=>changes%items(k))
                                if (e%first>=r%finish) exit
                                delta=len(e%replacement)-(e%last-e%first)
                                if (e%first>=r%start-1) span=span+max(0,delta)
                            end associate
                            k=k+1
                        end do
                        plain=span<=69.and.v%hash(q)/=0.and.v%hi(q)-v%lo(q)<=63
                    end if
                    if (m>0) then
                        if (.not.plain.or.r%start-rows(i-1)%finish>3.or. &
                            count(text(rows(i-1)%finish+1:max(rows(i-1)%finish,r%start-1))==achar(10))>1) then
                            call sort_names(names(:m),sort_use,extra)
                            m=0
                        end if
                    end if
                    if (plain) then
                        m=m+1
                        names(m)=q
                    else if (r%use_stmt.and.opts%enabled(sort_only).and.q>=p+7) then
                        if (spelling(v%text,v%lo,v%hi,p+2)/=',') cycle
                        if (spelling(v%text,v%lo,v%hi,p+3)/='only') cycle
                        if (spelling(v%text,v%lo,v%hi,p+4)/=':') cycle
                        if (mod(q-p,2)==0) cycle
                        do j=p+5,q,2
                            if (v%hash(j)==0) exit
                            if (j<q) then
                                if (spelling(v%text,v%lo,v%hi,j+1)/=',') exit
                            end if
                        end do
                        if (j>q) call sort_names([(j,j=p+5,q,2)],sort_only,extra)
                    end if
                end associate
            end do
            if (m>1) call sort_names(names(:m),sort_use,extra)
            call changes%combine(extra)
        end subroutine

        subroutine sort_names(tokens,rule,extra)
            integer, intent(in) :: tokens(:),rule
            type(edit_batch), intent(inout) :: extra
            integer :: i,j,t
            character(63) :: names(size(tokens)),name
            if (size(tokens)<2) return
            do i=1,size(tokens)
                t=tokens(i)
                if (v%hi(t)-v%lo(t)>63) return
                name=transfer(text(v%lo(t)+1:v%hi(t)),repeat(' ',v%hi(t)-v%lo(t)))
                j=i
                do while(j>1)
                    if (lower(names(j-1))<=lower(name)) exit
                    names(j)=names(j-1)
                    j=j-1
                end do
                names(j)=name
            end do
            do i=1,size(tokens)
                t=tokens(i)
                name=transfer(text(v%lo(t)+1:v%hi(t)),repeat(' ',v%hi(t)-v%lo(t)))
                if (names(i)/=name) call extra%append(v%lo(t),v%hi(t),trim(names(i)),rule)
            end do
        end subroutine

        ! Replace only gaps after outer argument separators. Measure the
        ! planned spelling so spacing and indentation need no second pass.
        subroutine wrap_lines()
            type(edit_batch) :: extra
            integer :: i,j,k,p,q,d,n,base,width,part,offset,at,prior(255),cuts(255)
            integer :: rule,step,limit
            logical :: rhs
            character(:), allocatable :: eol,replacement
            k=1
            calls: do i=1,size(rows)
                if (rows(i)%start==0.or.rows(i)%break_after.or.rows(i)%separated) cycle
                associate(r=>rows(i))
                    step=opts%continuation
                    if (r%call_stmt) then
                        rule=split_calls
                    else if (r%rule==align_declarations) then
                        rule=split_declarations
                        if (.not.opts%strict(indentation)) step=opts%declaration
                    else if (r%rule==align_assignments) then
                        rule=merge(split_expressions,split_arguments,opts%enabled(split_expressions))
                    else
                        cycle
                    end if
                    if (.not.opts%enabled(rule)) cycle
                    limit=opts%wrap_width(rule)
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
                    if (width<=limit.or.base>132-step) cycle
                    n=0
                    d=0
                    rhs=r%separator>0
                    do j=p,q
                        select case(spelling(v%text,v%lo,v%hi,j))
                        case('(','[','(/')
                            d=d+1
                        case(')',']','/)')
                            d=d-1
                        case('=','=>','::')
                            if (d==0) rhs=.true.
                        case(',', '+','-','//','.and.','.or.')
                            if (rule==split_expressions.and.d==1.and.rhs.and.opts%enabled(split_arguments)) then
                                if (spelling(v%text,v%lo,v%hi,j)==','.and.n==0) then
                                    rule=split_arguments
                                    limit=opts%wrap_width(rule)
                                    if (width<=limit) cycle calls
                                end if
                            end if
                            if (rule==split_expressions) then
                                if (.not.rhs.or.d/=0.or.j==p) cycle
                                if (spelling(v%text,v%lo,v%hi,j)==',') cycle
                                select case(spelling(v%text,v%lo,v%hi,j-1))
                                case('=','=>','+','-','*','/','**','//',',','.and.','.or.','.not.')
                                    cycle
                                end select
                            else
                                if (spelling(v%text,v%lo,v%hi,j)/=',') cycle
                                if (rule==split_declarations) then
                                    if (d/=0.or..not.rhs) cycle
                                else
                                    if (d/=1.or.(rule==split_arguments.and..not.rhs)) cycle
                                end if
                            end if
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
                                    if (j<=n) then
                                        if (e%last/=v%lo(cuts(j)+1)) exit
                                        prior(j)=k
                                    end if
                                else if (opts%fix(e%tag)) then
                                    part=part+len(e%replacement)-(e%last-e%first)
                                end if
                            end associate
                            k=k+1
                        end do
                        if (part+merge(2,0,j<=n)>limit) cycle calls
                        if (j<=n) offset=v%lo(cuts(j)+1)
                        part=base+step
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
                    replacement=' &'//eol//repeat(' ',base+step)
                    do j=1,n
                        if (prior(j)>0.and.(opts%fix(rule).or..not.(opts%diff.or.opts%write_file))) then
                            changes%items(prior(j))%replacement=replacement
                            changes%items(prior(j))%tag=rule
                        else
                            call extra%append(v%source_hi(cuts(j)),v%lo(cuts(j)+1),replacement,rule)
                        end if
                    end do
                    if (opts%fix(rule)) r%start=0
                end associate
            end do calls
            call changes%combine(extra)
        end subroutine

        logical function eligible(i,rule)
            integer, intent(in) :: i,rule
            eligible=rows(i)%start>0.and.merge(rows(i)%comment>0,rows(i)%rule==rule,rule==align_comments)
            if (rows(i)%start>0.and.rows(i)%rule==align_declarations) then
                if (rule==align_attributes) eligible=rows(i)%attribute>0
                if (rule==align_initializers) eligible=rows(i)%initializer>0
            end if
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
                    if (rule==align_attributes) marks(i)=r%attribute
                    if (rule==align_initializers) marks(i)=r%initializer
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
                                else if (e%tag==declaration_separator.and.rule==align_declarations) then
                                    prior(i)=k
                                    codes(i)=codes(i)+3-r%separator
                                    lengths(i)=lengths(i)+3-r%separator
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
                if (rule==align_attributes) goal=goal-1
                fits=j>i
                do p=i,j
                    delta=goal-columns(p)-(marks(p)-ends(p))
                    delta_code=merge(0,delta,rule==align_comments)
                    if (codes(p)+delta_code>132.or.lengths(p)+delta>512) fits=.false.
                end do
                if (fits) then
                    do p=i,j
                        gap=goal-columns(p)
                        if (rows(p)%separator>0.and.rule==align_declarations.and.prior(p)>0) then
                            if (opts%fix(rule)) changes%items(prior(p))%replacement=repeat(' ',gap)//':: '
                            cycle
                        end if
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
