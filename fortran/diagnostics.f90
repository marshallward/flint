! Read-only formatting rules. Semantic tokens supply scope and expression
! structure; indentation and all reported locations refer to physical bytes.
module format_diagnostics
    use iso_fortran_env, only: int64
    use formatting, only: policy, indentation, addition
    use expansion, only: semantic_source
    use syntax, only: statement, classify
    use declarations, only: spelling, group_end
    use bulk_scanner, only: fold_span, matches_key
    implicit none
    private
    public :: diagnose
    type block
        character(16) :: kind
        integer(int64) :: header,body
    end type
    integer, parameter :: unknown=0,integer_type=-1,real_type=-2
contains
    subroutine diagnose(opts,path,text,lo,hi,stmt,v,issues)
        type(policy), intent(in) :: opts
        character(*), intent(in) :: path
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),stmt(:)
        type(semantic_source), intent(in) :: v
        logical, intent(out) :: issues
        type(statement), allocatable :: st(:)
        integer, allocatable :: start(:),finish(:),lines(:),head(:),next(:),types(:)
        integer :: i,j,line,ns,s,pos,last,level
        issues=.false.
        ns=size(stmt)-1
        if (ns==0) return
        call classify(v%text,v%lo,v%hi,v%hash,v%stmt,v%units,st)
        allocate(start(count(text==achar(10))+count(text==achar(13))+1))
        allocate(finish(size(start)),lines(size(v%lo)))
        line=1
        start(1)=1
        i=1
        do while(i<=size(text))
            if (text(i)==achar(10).or.text(i)==achar(13)) then
                finish(line)=i-1
                if (text(i)==achar(13).and.i<size(text)) then
                    if (text(i+1)==achar(10)) i=i+1
                end if
                line=line+1
                start(line)=i+1
            end if
            i=i+1
        end do
        finish(line)=size(text)
        j=1
        do i=1,size(lines)
            do while(v%source_lo(i)>=finish(j))
                j=j+1
            end do
            lines(i)=j
        end do
        if (opts%enabled(indentation)) call check_indent()
        if (opts%enabled(addition)) call check_additions()
    contains
        function word(t) result(key)
            integer, intent(in) :: t
            character(16) :: key
            key=''
            if (t>0.and.t<=last) key=spelling(v%text,v%lo,v%hi,t)
        end function

        subroutine check_indent()
            type(block), allocatable :: stack(:)
            integer :: top,p,h,step,action,base,t,row,checked,first,prior
            integer(int64) :: expected,shared
            character(16) :: key,second,kind
            logical :: branch,closing,guard,opening
            allocate(stack(0:ns))
            stack(0)=block('',0,0)
            top=0
            row=1
            prior=0
            checked=0
            do s=1,ns
                p=st(s)%code
                last=v%stmt(s+1)
                key=word(p)
                second=word(p+1)
                kind=st(s)%kind
                if (kind=='assignment'.or.second=='='.or.second=='=>'.or.second=='%') key=''
                expected=stack(top)%body
                closing=key=='end'.or.kind=='end'.or.kind=='end-construct'.or.key=='endenum'
                branch=key=='else'.or.key=='elseif'.or.key=='elsewhere'
                guard=key=='case'.or.(key=='type'.and.second=='is').or. &
                    (key=='class'.and.(second=='is'.or.second=='default'))
                opening=.false.
                if (closing.or.branch.or.guard) then
                    if (closing) then
                        kind=key(4:)
                        if (key=='end') kind=second
                    else if (branch) then
                        kind='if'
                        if (key=='elsewhere') kind='where'
                    else
                        kind='select'
                    end if
                    do h=top,1,-1
                        if (kind/=''.and.stack(h)%kind/=kind) cycle
                        expected=merge(stack(h)%body,stack(h)%header,guard)
                        top=merge(h-1,h,closing)
                        exit
                    end do
                else if (kind=='contains') then
                    if (stack(top)%kind/='subroutine'.and.stack(top)%kind/='function') expected=stack(top)%header
                else
                    if (key=='enum') kind='enum'
                    if (kind=='procedure'.and.st(s)%name>0) opening=.true.
                    select case(kind)
                    case ('module','program','submodule','function','subroutine','interface','type', &
                          'if','do','select','associate','critical','enum','block','where','forall')
                        opening=.true.
                    end select
                end if
                do while(lo(stmt(s)+1)>=finish(row))
                    row=row+1
                end do
                first=row
                if (first/=prior) shared=expected
                if (first==prior.and.opening) expected=shared
                prior=first
                base=0
                do while(start(row)+base<=finish(row))
                    if (text(start(row)+base)/=' ') exit
                    base=base+1
                end do
                action=0
                if (key=='if'.and.second=='(') then
                    h=group_end(v%text,v%lo,v%hi,p+1,last)
                    if (h>0.and.h<last.and.word(h+1)/='then') action=v%source_lo(h+1)+1
                end if
                step=opts%continuation
                if (kind=='declaration'.and..not.opts%strict(indentation)) step=opts%declaration
                do t=stmt(s)+1,stmt(s+1)
                    do while(lo(t)>=finish(row))
                        row=row+1
                    end do
                    if (row==checked) cycle
                    checked=row
                    call check_line(row,first,expected,base,step,lo(t)+1==action)
                end do
                if (opening.or.guard) then
                    if (guard) kind='case'
                    step=opts%width
                    select case(kind)
                    case ('module','submodule','program')
                        if (.not.opts%module_contents) step=0
                    end select
                    top=top+1
                    stack(top)=block(kind,expected,expected+step)
                end if
            end do
        end subroutine

        subroutine check_line(row,first,expected,base,step,action)
            integer, intent(in) :: row,first,base,step
            integer(int64), intent(in) :: expected
            logical, intent(in) :: action
            integer :: k,actual
            integer(int64) :: minimum
            logical :: tab
            character(160) :: msg
            tab=.false.
            do k=start(row),finish(row)
                if (text(k)/=' '.and.text(k)/=achar(9)) exit
                if (text(k)==achar(9)) tab=.true.
            end do
            actual=k-start(row)
            if (tab) then
                msg='indentation must use spaces, not tabs'
            else if (row==first) then
                if (actual==expected) return
                write(msg,'(a,i0,a,i0)') 'expected ',expected,' spaces, found ',actual
            else
                minimum=int(base,int64)+step
                if (actual>=minimum.or.(action.and.actual==base+opts%width)) return
                if (action) then
                    write(msg,'(3(a,i0))') 'continuation: expected at least ',minimum, &
                        ' spaces (or ',base+opts%width,' for the IF action), found ',actual
                else
                    write(msg,'(2(a,i0))') 'continuation: expected at least ',minimum,' spaces, found ',actual
                end if
            end if
            issues=.true.
            print '(a,i0,a)',path//':',row,': indentation: '//trim(msg)
            print '(a)','  '//transfer(text(start(row):finish(row)),repeat(' ',finish(row)-start(row)+1))
        end subroutine

        ! Index declarations by lexical owner. Positive type codes refer to
        ! a derived-type scope, never an inferred type of an unknown call.
        subroutine check_additions()
            integer :: k,t,scope,pluses,result,number
            allocate(head(0:ubound(st,1)),next(ns),types(0:ubound(st,1)))
            head=0
            types=0
            do k=1,ns
                scope=st(k)%scope
                if (st(k)%kind=='type') then
                    next(k)=types(scope)
                    types(scope)=k
                else if (allocated(st(k)%decl%entities)) then
                    next(k)=head(scope)
                    head(scope)=k
                end if
            end do
            do s=1,ns
                last=v%stmt(s+1)
                pos=v%stmt(s)+1
                pluses=0
                do t=pos,last
                    if (v%text(v%lo(t)+1)=='+') pluses=pluses+1
                end do
                if (pluses<2) cycle
                level=0
                call scan_group('',result,number)
            end do
        end subroutine

        logical function same(a,b)
            integer, intent(in) :: a,b
            character(v%hi(a)-v%lo(a)) :: key
            same=.false.
            if (b==0) return
            if (v%hash(a)/=v%hash(b)) return
            call fold_span(v%text,v%lo(a),v%hi(a),key)
            same=matches_key(v%text,v%lo(b),v%hi(b),key)
        end function

        integer function lookup(t,owner,host,found) result(ty)
            integer, intent(in) :: t,owner
            logical, intent(in) :: host
            logical, intent(out) :: found
            integer :: scope,k,h,a,d,m
            scope=owner
            ty=unknown
            found=.false.
            do
                k=head(scope)
                do while(k/=0)
                    do h=1,size(st(k)%decl%entities)
                        if (.not.same(t,st(k)%decl%entities(h)%tokens%first)) cycle
                        found=.true.
                        a=st(k)%decl%spec%first
                        select case(spelling(v%text,v%lo,v%hi,a))
                        case ('integer')
                            ty=integer_type
                        case ('real','double')
                            ty=real_type
                        case ('type','class')
                            if (a+2>st(k)%decl%spec%last) return
                            m=scope
                            do
                                d=types(m)
                                do while(d/=0)
                                    if (same(a+2,st(d)%name)) then
                                        ty=d
                                        return
                                    end if
                                    d=next(d)
                                end do
                                if (m==0) exit
                                m=st(m)%scope
                            end do
                        end select
                        return
                    end do
                    k=next(k)
                end do
                if (.not.host.or.scope==0) return
                scope=st(scope)%scope
            end do
        end function

        integer function numeric(a,b)
            integer, intent(in) :: a,b
            numeric=unknown
            if (a<0.and.b<0) numeric=min(a,b)
        end function

        recursive subroutine scan_group(closing,ty,number)
            character(*), intent(in) :: closing
            integer, intent(out) :: ty,number
            integer :: before,value
            ty=unknown
            number=0
            level=level+1
            if (level>256) pos=last+1
            do while(pos<=last)
                if (closing/=''.and.word(pos)==closing) then
                    pos=pos+1
                    exit
                end if
                before=pos
                value=sum_type()
                if (pos==before) then
                    pos=pos+1
                else
                    number=number+1
                    if (number==1) then
                        ty=value
                    else
                        ty=numeric(ty,value)
                    end if
                end if
            end do
            level=level-1
        end subroutine

        recursive integer function sum_type() result(ty)
            integer :: begin,terms,right,before
            logical :: plus
            begin=pos
            terms=1
            ty=product_type()
            do while(pos<=last)
                plus=word(pos)=='+'
                if (.not.plus.and.word(pos)/='-') exit
                if (.not.plus) then
                    call record(begin,terms,ty)
                    terms=1
                end if
                pos=pos+1
                before=pos
                right=product_type()
                if (before==pos) then
                    ty=unknown
                    return
                end if
                ty=numeric(ty,right)
                if (plus) terms=terms+1
            end do
            call record(begin,terms,ty)
        end function

        recursive integer function product_type() result(ty)
            integer :: right
            ty=primary()
            do while(pos<=last)
                select case(word(pos))
                case ('*','/','**')
                    pos=pos+1
                    right=primary()
                    ty=numeric(ty,right)
                case default
                    exit
                end select
            end do
        end function

        recursive integer function primary() result(ty)
            integer :: t,k,args,number
            logical :: found
            character(16) :: key
            character(2) :: closing
            ty=unknown
            do while(pos<=last)
                key=word(pos)
                if (key/='+'.and.key/='-') exit
                pos=pos+1
            end do
            if (pos>last) return
            t=pos
            closing=''
            select case(key)
            case ('(')
                closing=')'
            case ('[')
                closing=']'
            case ('(/')
                closing='/)'
            end select
            if (closing/='') then
                pos=pos+1
                call scan_group(closing,ty,number)
                if (number/=1) ty=unknown
                return
            end if
            if (v%hash(t)==0) then
                k=v%lo(t)+1
                if (v%text(k)=='.') k=k+1
                if (k>v%hi(t)) return
                if (v%text(k)<'0'.or.v%text(k)>'9') return
                pos=pos+1
                ty=integer_type
                do k=v%lo(t)+1,v%hi(t)
                    if (v%text(k)=='_') exit
                    if (index('.eEdDqQ',v%text(k))>0) ty=real_type
                end do
                return
            end if
            pos=pos+1
            ty=lookup(t,st(s)%scope,.true.,found)
            do while(pos<=last)
                select case(word(pos))
                case ('(')
                    pos=pos+1
                    call scan_group(')',args,number)
                    if (found) cycle
                    select case(key)
                    case ('real','dble','float')
                        ty=real_type
                    case ('int','nint','ceiling','floor','size','lbound','ubound','len')
                        ty=integer_type
                    case ('abs','min','max','sum')
                        ty=args
                    end select
                case ('%')
                    pos=pos+1
                    if (pos>last) then
                        ty=unknown
                        return
                    end if
                    if (v%hash(pos)==0) then
                        ty=unknown
                        return
                    end if
                    k=ty
                    ty=unknown
                    if (k>0) ty=lookup(pos,k,.false.,found)
                    key=''
                    pos=pos+1
                case default
                    exit
                end select
            end do
        end function

        subroutine record(begin,terms,ty)
            integer, intent(in) :: begin,terms,ty
            integer :: a,b,k,m
            character(:), allocatable :: original
            logical :: space
            if (terms<3.or.ty/=real_type) return
            issues=.true.
            a=lo(stmt(s)+1)+1
            b=hi(stmt(s+1))
            if (s>1) then
                do k=a-1,hi(stmt(s))+1,-1
                    if (text(k)==';') a=k
                    if (iachar(text(k))>32.or.text(k)==achar(10).or.text(k)==achar(13)) exit
                end do
            end if
            do while(b<size(text))
                if (text(b+1)==achar(10).or.text(b+1)==achar(13)) exit
                b=b+1
                if (text(b)==';') exit
            end do
            allocate(character(b-a+1) :: original)
            m=0
            space=.false.
            do k=a,b
                if (iachar(text(k))<=32) then
                    space=m>0
                    cycle
                end if
                if (space) then
                    m=m+1
                    original(m:m)=' '
                    space=.false.
                end if
                m=m+1
                original(m:m)=text(k)
            end do
            print '(a,i0,a,i0,a)',path//':',lines(begin),': real-addition-parentheses: ',terms, &
                ' terms in an unparenthesized real addition chain'
            print '(a)','  '//original(:m)
        end subroutine
    end subroutine
end module
