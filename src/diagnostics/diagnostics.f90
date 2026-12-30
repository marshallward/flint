! Formatting rules. Semantic tokens supply scope and expression
! structure; indentation and all reported locations refer to physical bytes.
module format_diagnostics
    use iso_fortran_env, only: int64,int8
    use bulk_scanner, only: code_token, signature, directive
    use source_edits, only: edit_batch
    use formatting, only: policy, indentation, addition
    use format_rules, only: continuation_indent, split_statements
    use semantic_views, only: semantic_source
    use expression_bindings, only: association_at
    use expression_types, only: association_table, collect_associations
    use syntax, only: statement, classify
    use declarations, only: spelling
    use symbols, only: local_names
    use declared_types, only: whole, floating, derived, entity_ref, numeric_type, integer_type, real_type
    use binding_maps, only: binding_result, binding_map, unbound, intrinsic_binding
    use flint_statements, only: stmt_branch, stmt_contains, stmt_declaration, stmt_function, stmt_guard, stmt_module, &
        stmt_program, stmt_submodule, stmt_subroutine
    implicit none
    private
    public :: diagnose, diagnostic_batch
    integer, parameter :: tabs=1, wrong_indent=2, continuation=3, if_action=4, real_sum=5
    ! A finding borrows its excerpt from the immutable physical snapshot.
    ! Keep numbers, not rendered messages, while waiting for ordered output.
    type finding
        integer(int64) :: expected=0
        integer :: kind,row,first,last,actual=0,alternative=0
        integer :: rule=indentation
    end type
    type diagnostic_batch
        private
        type(finding), allocatable :: items(:)
        integer :: n=0
    contains
        procedure, private :: append
        procedure :: emit
    end type
    type indentation_levels
        integer(int64) :: header=0,body=0
    end type
    integer, parameter :: unknown=0
contains
    subroutine append(self,item)
        class(diagnostic_batch), intent(inout) :: self
        type(finding), intent(in) :: item
        type(finding), allocatable :: larger(:)
        if (.not.allocated(self%items)) allocate(self%items(32))
        if (self%n==size(self%items)) then
            allocate(larger(2*self%n))
            larger(:self%n)=self%items
            call move_alloc(larger,self%items)
        end if
        self%n=self%n+1
        self%items(self%n)=item
    end subroutine

    subroutine diagnose(opts,text,lo,hi,stmt,ends,kinds,v,linked,report,ok,edits)
        type(policy), intent(in) :: opts
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),stmt(:)
        integer, intent(in) :: ends(:)
        integer(int8), intent(in) :: kinds(:)
        type(semantic_source), intent(in) :: v
        type(binding_map), intent(in) :: linked
        type(diagnostic_batch), intent(out) :: report
        logical, intent(out) :: ok
        type(edit_batch), optional, intent(out) :: edits
        type(statement), allocatable :: st(:)
        integer, allocatable :: start(:),finish(:)
        type(local_names) :: names
        type(association_table) :: aliases
        integer :: i,line,ns,s,pos,last,level
        ok=linked%valid_for(v)
        if (.not.ok) return
        ns=size(stmt)-1
        if (ns==0) return
        call classify(v%text,v%lo,v%hi,v%hash,v%stmt,v%units,st)
        allocate(start(count(text==achar(10))+count(text==achar(13))+1))
        allocate(finish(size(start)))
        line=1
        start(1)=1
        if (size(kinds)>0) then
            if (kinds(1)==signature) start(1)=ends(1)+1
        end if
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
        if (opts%enabled(indentation).or.opts%enabled(continuation_indent).or.opts%enabled(split_statements)) &
            call check_indent()
        if (opts%enabled(addition)) call check_additions()
    contains
        function word(t) result(key)
            integer, intent(in) :: t
            character(16) :: key
            key=''
            if (t>0.and.t<=last) key=spelling(v%text,v%lo,v%hi,t)
        end function

        subroutine check_indent()
            type(indentation_levels), allocatable :: layout(:)
            integer :: parent,step,action,base,t,row,checked,first,prior,left
            integer(int64) :: expected,shared
            logical :: separate
            separate=opts%enabled(split_statements).and.present(edits).and..not.v%configured.and..not.any(kinds==directive)
            allocate(layout(0:ubound(st,1)))
            row=1
            prior=0
            checked=0
            t=1
            do s=1,ns
                parent=st(s)%parent
                expected=layout(parent)%body
                if (st(parent)%closing == s .or. st(s)%kind == stmt_branch) then
                    expected=layout(parent)%header
                else if (st(s)%kind == stmt_guard) then
                    expected=layout(parent)%header+merge(opts%width,0,opts%indent_cases)
                    layout(parent)%body=expected+opts%width
                else if (st(s)%kind == stmt_contains) then
                    if (st(parent)%kind /= stmt_subroutine .and. st(parent)%kind /= stmt_function) expected = layout(parent)%header
                end if
                do while(lo(stmt(s)+1)>=finish(row))
                    row=row+1
                end do
                first=row
                if (first/=prior) shared=expected
                if (first==prior.and.st(s)%opens.and..not.(separate.and.opts%fix(split_statements))) expected=shared
                prior=first
                base=0
                do while(start(row)+base<=finish(row))
                    if (text(start(row)+base)/=' ') exit
                    base=base+1
                end do
                if (separate.and.s>1) call separate_statement(row,base,expected)
                action=0
                if (st(s)%action>0) action=v%source_lo(st(s)%action)+1
                step=opts%continuation
                if (st(s)%kind == stmt_declaration .and. .not. opts%strict(indentation)) step = opts%declaration
                if (opts%align_open.and.opts%enabled(continuation_indent)) then
                    do left=stmt(s)+1,stmt(s+1)
                        if (hi(left)>finish(first)) exit
                        if (text(lo(left)+1)/='('.and.text(lo(left)+1)/='[') cycle
                        step=max(1,hi(left)-lo(stmt(s)+1))
                        exit
                    end do
                end if
                ! Physical fragments still need indentation checks even
                ! when they have been combined into one logical token.
                do while(t<=size(ends))
                    if (ends(t)>hi(stmt(s+1))) exit
                    left=0
                    if (t>1) left=ends(t-1)
                    t=t+1
                    if (kinds(t-1)/=code_token) cycle
                    do while(left>=finish(row))
                        row=row+1
                    end do
                    if (row==checked) cycle
                    checked=row
                    if (opts%enabled(indentation).or.opts%enabled(continuation_indent)) then
                        if (opts%flush_labels.and.text(lo(stmt(s)+1)+1)>='0'.and.text(lo(stmt(s)+1)+1)<='9') then
                            call check_line(row,first,0_int64,base,step,left+1==action)
                        else
                            call check_line(row,first,expected,base,step,left+1==action)
                        end if
                    end if
                end do
                if (st(s)%opens) then
                    step=opts%width
                    select case(st(s)%kind)
                    case (stmt_module, stmt_submodule, stmt_program)
                        if (.not.opts%module_contents) step=0
                    end select
                    layout(s)=indentation_levels(expected,expected+step)
                end if
            end do
        end subroutine

        subroutine separate_statement(row,base,expected)
            integer, intent(in) :: row,base
            integer(int64), intent(in) :: expected
            integer :: a,b,p,width
            character(:), allocatable :: eol
            a=hi(stmt(s))
            b=lo(stmt(s)+1)
            if (a<start(row).or.b<=a) return
            if (count(text(a+1:b)==';')/=1) return
            if (any(text(a+1:b)/=';'.and.text(a+1:b)/=' '.and.text(a+1:b)/=achar(9))) return
            width=base
            if (opts%enabled(indentation).and.opts%fix(indentation)) then
                if (expected>132) return
                width=int(expected)
            end if
            p=finish(row)+1
            eol=achar(10)
            if (p<=size(text)) then
                eol=transfer(text(p:start(row+1)-1),repeat(' ',start(row+1)-p))
            else if (row>1) then
                p=finish(row-1)+1
                eol=transfer(text(p:start(row)-1),repeat(' ',start(row)-p))
            end if
            call edits%append(a,b,eol//repeat(' ',width),split_statements)
        end subroutine

        subroutine check_line(row,first,expected,base,step,action)
            integer, intent(in) :: row,first,base,step
            integer(int64), intent(in) :: expected
            logical, intent(in) :: action
            integer :: k,actual
            integer(int64) :: minimum,target,origin
            logical :: tab
            type(finding) :: item
            if (row==first.and..not.opts%enabled(indentation)) return
            if (row/=first.and.opts%skip(continuation_indent)) return
            tab=.false.
            do k=start(row),finish(row)
                if (text(k)/=' '.and.text(k)/=achar(9)) exit
                if (text(k)==achar(9)) tab=.true.
            end do
            actual=k-start(row)
            item%row=row
            item%first=start(row)
            item%last=finish(row)
            item%actual=actual
            item%rule=indentation
            target=expected
            if (row/=first) then
                if (opts%enabled(continuation_indent)) item%rule=continuation_indent
                origin=base
                if (opts%enabled(indentation).and.opts%fix(indentation)) origin=expected
                minimum=origin+step
                target=minimum
                if (action) target=origin+opts%width
            end if
            if (tab) then
                item%kind=tabs
            else if (row==first) then
                if (actual==expected) return
                item%kind=wrong_indent
                item%expected=expected
            else
                if (opts%align_open.and.item%rule==continuation_indent) then
                    if (actual==target) return
                else if (actual>=minimum.or.(action.and.actual==target)) then
                    return
                end if
                item%kind=merge(if_action,continuation,action)
                item%expected=minimum
                if (action) item%alternative=int(min(target,int(huge(actual),int64)))
            end if
            if (present(edits).and.opts%fix(item%rule).and.(opts%diff.or.opts%write_file).and.target<=132) then
                call edits%append(item%first-1,item%first-1+actual,repeat(' ',int(target)),item%rule)
                return
            end if
            call report%append(item)
        end subroutine

        subroutine check_additions()
            integer :: t,pluses,result,number
            call names%build(st,v%hash)
            call collect_associations(v,st,names,aliases)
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

        ! Positive type codes refer to derived-type scopes. Resolve a type
        ! name at the declaration, not at the use of the object.
        integer function lookup(t,owner,host,found) result(ty)
            integer, intent(in) :: t,owner
            logical, intent(in) :: host
            logical, intent(out) :: found
            integer :: k,a
            type(entity_ref) :: definition
            type(binding_result) :: answer
            ! An associate name hides an outer declaration even when the
            ! selector's type is unknown. Component lookup stays in its type.
            if (host.and.aliases%count>0) then
                k=association_at(v,t,owner,names,aliases%names(:aliases%count))
                if (k/=0) then
                    found=.true.
                    ty=unknown
                    select case(aliases%values(k)%category)
                    case (whole)
                        ty=integer_type
                    case (floating)
                        ty=real_type
                    case (derived)
                        ty=aliases%values(k)%definition
                    end select
                    return
                end if
            end if
            answer=names%lookup(v%text,v%lo,v%hi,v%hash,t,owner,host,linked)
            ty=answer%numeric
            found=answer%kind/=unbound.and.answer%kind/=intrinsic_binding
            k=answer%declaration
            if (k==0.or.ty/=unknown.or.k>ubound(st,1)) return
            if (.not.allocated(st(k)%decl)) return
            a=st(k)%decl%spec%first
            ty=numeric_type(spelling(v%text,v%lo,v%hi,a))
            select case(spelling(v%text,v%lo,v%hi,a))
            case ('type','class')
                if (a+2>st(k)%decl%spec%last) return
                definition=names%find(v%text,v%lo,v%hi,v%hash,a+2,st(k)%scope,host=.true.,derived=.true.)
                ty=definition%statement
            end select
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
            integer :: a,b,k,left,right,mid
            if (terms<3.or.ty/=real_type) return
            ! Look up only reported sums, not every semantic token.
            left=1
            right=line
            do while(left<right)
                mid=left+(right-left)/2
                if (v%source_lo(begin)>=finish(mid)) then
                    left=mid+1
                else
                    right=mid
                end if
            end do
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
            call report%append(finding(kind=real_sum,row=left,first=a,last=b,actual=terms))
        end subroutine
    end subroutine

    ! Flush whole records in groups. In particular, error_unit can be
    ! unbuffered, so avoid two separate writes per indentation finding.
    subroutine emit(self,unit,path,text,issues,mask)
        class(diagnostic_batch), intent(in) :: self
        integer, intent(in) :: unit
        character(*), intent(in) :: path
        character, intent(in) :: text(:)
        logical, intent(out) :: issues
        logical, optional, intent(in) :: mask(:)
        character(:), allocatable :: buffer
        ! Longest message, four decimal integers and record separators.
        integer, parameter :: overhead=192
        integer :: i,k,n,first
        logical :: space
        issues=.false.
        if (self%n==0) return
        ! Allow even an oversized physical line in one record.
        allocate(character(max(32768,len(path)+overhead+ &
            maxval(self%items(:self%n)%last-self%items(:self%n)%first+1))) :: buffer)
        n=0
        do i=1,self%n
            associate(item=>self%items(i))
                if (present(mask)) then
                    if (mask(item%row)) cycle
                end if
                issues=.true.
                if (len(buffer)-n<len(path)+overhead+item%last-item%first+1) call flush_records()
                call put(path)
                call put(':')
                call number(int(item%row,int64))
                if (item%kind==real_sum) then
                    call put(': real-addition-parentheses: ')
                    call number(int(item%actual,int64))
                    call put(' terms in an unparenthesized real addition chain'//achar(10)//'  ')
                    first=n
                    space=.false.
                    do k=item%first,item%last
                        if (iachar(text(k))<=32) then
                            space=n>first
                            cycle
                        end if
                        if (space) call put(' ')
                        space=.false.
                        call put(text(k))
                    end do
                else
                    if (item%rule==continuation_indent) then
                        call put(': continuation-indent: ')
                    else
                        call put(': indentation: ')
                    end if
                    if (item%kind==tabs) then
                        call put('indentation must use spaces, not tabs')
                    else
                        if (item%kind==wrong_indent) then
                            call put('expected ')
                        else
                            call put('continuation: expected at least ')
                        end if
                        call number(item%expected)
                        call put(' spaces')
                        if (item%kind==if_action) then
                            call put(' (or ')
                            call number(int(item%alternative,int64))
                            call put(' for the IF action)')
                        end if
                        call put(', found ')
                        call number(int(item%actual,int64))
                    end if
                    call put(achar(10)//'  ')
                    do k=item%first,item%last
                        n=n+1
                        buffer(n:n)=text(k)
                    end do
                end if
                call put(achar(10))
            end associate
        end do
        call flush_records()
    contains
        subroutine flush_records()
            write(unit,'(a)') buffer(:n-1)
            n=0
        end subroutine

        subroutine put(value)
            character(*), intent(in) :: value
            buffer(n+1:n+len(value))=value
            n=n+len(value)
        end subroutine

        ! All source positions, widths and term counts are nonnegative.
        subroutine number(value)
            integer(int64), intent(in) :: value
            integer(int64) :: rest
            integer :: j
            character(19) :: digits
            rest=value
            j=len(digits)
            do
                digits(j:j)=achar(48+int(mod(rest,10_int64)))
                rest=rest/10
                if (rest==0) exit
                j=j-1
            end do
            call put(digits(j:))
        end subroutine
    end subroutine
end module
