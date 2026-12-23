! A second token stream for analysis. Original byte offsets and lexemes never
! change. Each replacement body is scanned once per definition, and its
! references are resolved at use. Arguments and repeated tokens share spellings.
module expansion
    use iso_fortran_env, only: int8, error_unit
    use bulk_scanner, only: index_source, outline, directive, separator, code_token, folded_code
    use preprocessing, only: macro_table, macro_timeline, snapshot_id, initial_snapshot
    use conditions, only: argument, arguments, identifier
    use syntax, only: unit, collect_units
    implicit none
    private
    public :: semantic_source, expand_source, occurrence_set, expansion_workspace, name_hash

    ! Semantic occurrences of one physical name. An alias supplies lookup
    ! context only; its generated spelling is not a physical edit range.
    type occurrence_set
        type(snapshot_id) :: snapshot=initial_snapshot
        integer, allocatable :: tokens(:)
        logical :: expanded=.false., opaque=.false., alias=.false.
    end type

    type invocation
        integer :: statement, left, right, first, last
        logical :: opaque=.false.
    end type
    type semantic_source
        type(snapshot_id) :: snapshot=initial_snapshot
        ! Logical spellings precede macro bodies. source_lo/source_hi
        ! always address the original file, including continuation gaps.
        character, allocatable :: text(:)
        integer, allocatable :: lo(:),hi(:),hash(:),stmt(:),candidate(:)
        type(unit), allocatable :: units(:)
        integer, allocatable :: source_lo(:),source_hi(:)
        ! Only needed for repeated macro arguments after implicit padding.
        integer, allocatable :: argument_lo(:)
        type(invocation), allocatable :: expansions(:)
        integer :: count=0
        logical :: configured=.false.
    contains
        procedure :: expanded_statement
        procedure :: occurrences
    end type
    type piece
        integer :: lo,hi,hash
    end type
    type sequence
        type(piece), allocatable :: tokens(:)
        integer :: n=0
        ! Boundaries after nested calls in traditional replacement text.
        integer, allocatable :: joins(:)
        integer :: njoin=0
    end type
    type definition
        type(argument), allocatable :: params(:)
        type(piece), allocatable :: body(:)
        logical, allocatable :: paste(:)
        logical :: busy=.false.
        integer :: touched=0
    end type
    type name_versions
        integer :: next=0,first=0,last=0
    end type
    ! One scratch index per worker and translation unit. Compiled bodies
    ! contain offsets into one view, so only the name index survives reuse.
    type expansion_workspace
        private
        type(snapshot_id) :: inputs=initial_snapshot
        type(definition), allocatable :: defs(:)
        type(name_versions), allocatable :: names(:)
        integer, allocatable :: buckets(:),versions(:)
        integer :: touched=0
    end type
contains
    integer function name_hash(name) result(h)
        character(*), intent(in) :: name
        integer :: j
        h=0
        do j=1,len(name)
            h=ieor(ishftc(h,5),folded_code(name(j:j)))
        end do
        if (h==0) h=1
    end function

    subroutine prepare(work,history)
        type(expansion_workspace), intent(inout) :: work
        class(macro_table), intent(in) :: history
        integer, allocatable :: owner(:)
        integer :: n,i,h,k,total
        n=history%used
        if (allocated(work%defs)) then
            if (size(work%defs)==n.and.work%inputs%matches(history%inputs)) then
                do while(work%touched/=0)
                    i=work%touched
                    work%touched=work%defs(i)%touched
                    ! GNU Fortran 10 needs explicit unallocated arrays of derived types.
                    work%defs(i)=definition(params=null(),body=null(),paste=null())
                end do
                return
            end if
            work=expansion_workspace(defs=null(),names=null())
        end if
        work%inputs=history%inputs
        allocate(work%defs(n),work%names(n),work%versions(n),owner(n))
        allocate(work%buckets(0:max(0,2*n)),source=0)
        ! Group by exact name, using the first event as its hash-chain
        ! representative. Pack ordered event numbers into contiguous slices.
        do i=1,n
            associate(name=>history%entries(i)%item%name)
                h=modulo(name_hash(name),size(work%buckets))
                k=work%buckets(h)
                do while(k/=0)
                    if (history%entries(k)%item%name==name) exit
                    k=work%names(k)%next
                end do
                if (k==0) then
                    k=i
                    work%names(k)%next=work%buckets(h)
                    work%buckets(h)=k
                end if
                owner(i)=k
                work%names(k)%last=work%names(k)%last+1
            end associate
        end do
        total=0
        do i=1,n
            associate(group=>work%names(i))
                group%first=total+1
                total=total+group%last
                group%last=group%first-1
            end associate
        end do
        do i=1,n
            associate(group=>work%names(owner(i)))
                group%last=group%last+1
                work%versions(group%last)=i
            end associate
        end do
    end subroutine

    ! For consumers visiting statements in order, start next at one.
    logical function expanded_statement(self,s,next) result(changed)
        class(semantic_source), intent(in) :: self
        integer, intent(in) :: s
        integer, intent(inout) :: next
        changed=.false.
        do while(next<=self%count)
            if (self%expansions(next)%statement>=s) then
                changed=self%expansions(next)%statement==s
                return
            end if
            next=next+1
        end do
    end function

    ! Invocation covers are ordered, even when an argument's spelling
    ! offsets repeat or are reordered. A discarded argument has no hits.
    subroutine occurrences(self,s,left,right,hits)
        class(semantic_source), intent(in) :: self
        integer, intent(in) :: s,left,right
        type(occurrence_set), intent(out) :: hits
        integer :: a,b,k,n
        hits%snapshot=self%snapshot
        a=1
        b=self%count+1
        do while(a<b)
            k=a+(b-a)/2
            if (self%expansions(k)%right<=left) then
                a=k+1
            else
                b=k
            end if
        end do
        if (a<=self%count) then
            associate(site=>self%expansions(a))
                if (site%statement==s.and.site%left<=left.and.right<=site%right) then
                    hits%expanded=.true.
                    hits%opaque=site%opaque
                    if (site%left==left.and.site%right==right.and.site%first==site%last) then
                        hits%alias=.true.
                        hits%tokens=[site%first]
                        return
                    end if
                    if (allocated(self%argument_lo)) then
                        call arguments_at(self%argument_lo)
                    else
                        call arguments_at(self%lo)
                    end if
                    return
                end if
            end associate
        end if
        a=self%stmt(s)+1
        b=self%stmt(s+1)+1
        do while(a<b)
            k=a+(b-a)/2
            if (self%source_lo(k)<left) then
                a=k+1
            else
                b=k
            end if
        end do
        if (a<=self%stmt(s+1)) then
            if (self%source_lo(a)==left.and.self%source_hi(a)==right) then
                hits%tokens=[a]
                return
            end if
        end if
        allocate(hits%tokens(0))
    contains
        subroutine arguments_at(offset)
            integer, intent(in) :: offset(:)
            associate(site=>self%expansions(a))
                allocate(hits%tokens(count(offset(site%first:site%last)==left)))
                n=0
                do k=site%first,site%last
                    if (offset(k)/=left) cycle
                    n=n+1
                    hits%tokens(n)=k
                end do
            end associate
        end subroutine
    end subroutine

    subroutine expand_source(path,text,lo,hi,hash,stmt,history,view,ok,physical_hi,ends,kinds,timeline,workspace,physical_lo)
        character(*), intent(in) :: path
        character, intent(in) :: text(:)
        integer, target, intent(in) :: lo(:)
        integer, intent(in) :: hi(:),hash(:),stmt(:)
        integer, optional, target, intent(in) :: physical_lo(:)
        integer, pointer :: loc(:)
        integer, optional, intent(in) :: physical_hi(:)
        integer, intent(in) :: ends(:)
        integer(int8), intent(in) :: kinds(:)
        class(macro_table), intent(in) :: history
        type(semantic_source), intent(out) :: view
        logical, intent(out) :: ok
        type(macro_timeline), optional, intent(in) :: timeline
        type(expansion_workspace), optional, target, intent(inout) :: workspace
        type(expansion_workspace), target :: local
        type(expansion_workspace), pointer :: work
        type(definition), contiguous, pointer :: defs(:)
        type(sequence) :: output
        type(piece), allocatable :: input(:)
        type(piece), allocatable :: fragments(:)
        integer, allocatable :: starts(:)
        integer, allocatable :: events(:)
        integer :: point,next_change
        integer :: epoch,used,s,nt,ns,i,j,first,last,ne,budget,where,join_budget

        logical :: opaque
        view%configured=history%configured
        loc=>lo
        if (present(physical_lo)) loc=>physical_lo(:size(lo))
        nt=stmt(size(stmt))
        ns=size(stmt)-1
        used=size(text)
        allocate(view%text(used),view%stmt(ns+1),view%expansions(16))
        view%text=text
        ! Expansion never reads beyond the current statement. Avoid
        ! materializing another file-sized copy of the input triples.
        allocate(input(max(0,maxval(stmt(2:)-stmt(:ns)))),output%tokens(max(nt,16)))
        work=>local
        if (present(workspace)) work=>workspace
        call prepare(work,history)
        defs=>work%defs
        epoch=0
        point=0
        ok=.true.
        if (present(physical_hi).and.history%used>0) then
            call split_names()
            if (.not.ok) return
            epoch=0
            point=0
        end if
        do s=1,ns
            first=stmt(s)+1
            last=stmt(s+1)
            where=lo(first)
            view%stmt(s)=output%n
            budget=1048576
            join_budget=1048576
            ! A directive may even occur between continuation lines.
            do while(first<=last)
                call advance(loc(first))
                j=last
                if (loc(j)>=next_change) then
                    do while(j>first)
                        if (loc(j)<next_change) exit
                        j=j-1
                    end do
                end if
                do i=first,j
                    input(i-first+1)=piece(lo(i),hi(i),hash(i))
                end do
                call expand(input(:j-first+1),output,0)
                if (.not.ok) return
                first=j+1
            end do
        end do
        nt=output%n
        view%stmt(ns+1)=nt
        deallocate(input)
        allocate(view%lo(nt),view%hi(nt),view%hash(nt))
        view%lo=output%tokens(:nt)%lo
        view%hi=output%tokens(:nt)%hi
        view%hash=output%tokens(:nt)%hash
        deallocate(output%tokens)
        allocate(view%source_lo(nt),view%source_hi(nt))
        view%source_lo=view%lo
        view%source_hi=view%hi
        do i=1,view%count
            associate(callsite=>view%expansions(i))
                view%source_lo(callsite%first:callsite%last)=callsite%left
                view%source_hi(callsite%first:callsite%last)=callsite%right
            end associate
        end do
        ! After projecting replacements onto their outer invocation, both
        ! lists are in source order, including repeated and empty expansions.
        if (present(physical_hi)) then
            j=1
            do i=1,nt
                do while(hi(j)<view%source_hi(i))
                    j=j+1
                end do
                view%source_hi(i)=physical_hi(j)
            end do
            j=1
            do i=1,view%count
                do while(hi(j)<view%expansions(i)%right)
                    j=j+1
                end do
                view%expansions(i)%right=physical_hi(j)
            end do
            if (present(physical_lo)) then
                ! Implicit padding in a fixed-form literal can shift the
                ! spellings of subsequent tokens beyond their source bytes.
                j=1
                do i=1,nt
                    do while(lo(j)<view%source_lo(i))
                        j=j+1
                    end do
                    view%source_lo(i)=loc(j)
                end do
                j=1
                do i=1,view%count
                    do while(lo(j)<view%expansions(i)%left)
                        j=j+1
                    end do
                    view%expansions(i)%left=loc(j)
                end do
                if (view%count>0.and.any(lo/=loc)) call map_arguments()
            end if
        end if
        allocate(events(ns),view%candidate(ns))
        call outline(view%text,view%lo,view%hi,view%stmt,events,view%candidate,ne)
        call collect_units(view%text,view%lo,view%hi,view%stmt,events(:ne),view%units)
    contains
        subroutine map_arguments()
            integer :: k,a,b,mid
            allocate(view%argument_lo(nt),source=-1)
            do k=1,nt
                if (view%lo(k)>=size(text)) cycle
                a=1
                b=size(lo)+1
                do while(a<b)
                    mid=(a+b)/2
                    if (lo(mid)<view%lo(k)) then
                        a=mid+1
                    else
                        b=mid
                    end if
                end do
                if (a<=size(lo)) view%argument_lo(k)=loc(a)
            end do
        end subroutine
        ! Header checkpoints jump directly to the global version, including
        ! when a parent resumes after a nested header.
        subroutine advance(offset)
            integer, intent(in) :: offset
            if (present(timeline)) then
                do while(point<timeline%used)
                    next_change=timeline%points(point+1)%offset
                    if (next_change>offset) return
                    point=point+1
                    epoch=timeline%points(point)%version
                end do
            else
                do while(epoch<history%used)
                    next_change=history%entries(epoch+1)%offset
                    if (next_change>offset) return
                    epoch=epoch+1
                end do
            end if
            next_change=huge(next_change)
        end subroutine

        integer function visible(k) result(idx)
            integer, intent(in) :: k
            integer :: a,b,mid
            idx=0
            if (k>epoch) return
            a=work%names(k)%first
            b=work%names(k)%last
            do while(a<b)
                mid=a+(b-a+1)/2
                if (work%versions(mid)>epoch) then
                    b=mid-1
                else
                    a=mid
                end if
            end do
            idx=work%versions(a)
            if (.not.allocated(history%entries(idx)%item%replacement)) idx=0
        end function

        ! CPP sees the individual names before Fortran removes ampersands.
        ! Keep original offsets on input (even inside a macro argument).
        ! A sparse table suppresses lookup of the newly joined spelling.
        subroutine split_names()
            integer :: t,r,p,q,idx,h,code,n,depth,f,left
            character(:), allocatable :: name,part
            r=1
            f=count(hash(:nt)/=0.and.hi(:nt)-lo(:nt)/=physical_hi(:nt)-loc(:nt))
            if (f==0) return
            allocate(fragments(f),starts(f))
            f=0
            do t=1,nt
                if (hash(t)==0.or.hi(t)-lo(t)==physical_hi(t)-loc(t)) cycle
                f=f+1
                starts(f)=lo(t)
                where=lo(t)
                name=''
                p=lo(t)
                do while(p<hi(t))
                    do while(r<=size(ends))
                        if (ends(r)>loc(t).and.kinds(r)==code_token) exit
                        r=r+1
                    end do
                    if (r>size(ends)) then
                        call fail('missing identifier fragment')
                        return
                    end if
                    left=0
                    if (r>1) left=ends(r-1)
                    call advance(left)
                    q=min(hi(t),p+ends(r)-max(left,loc(t)))
                    part=transfer(text(p+1:q),repeat(' ',q-p))
                    if (epoch>0) then
                        do depth=1,64
                            idx=work%buckets(modulo(name_hash(part),size(work%buckets)))
                            do while(idx/=0)
                                if (history%entries(idx)%item%name==part) exit
                                idx=work%names(idx)%next
                            end do
                            if (idx/=0) idx=visible(idx)
                            if (idx==0) exit
                            associate(item=>history%entries(idx)%item)
                                if (item%function_like.or.item%replacement==part) exit
                                part=item%replacement
                            end associate
                        end do
                        if (depth>64) then
                            call fail('recursive macro in continued identifier')
                            return
                        end if
                    end if
                    name=name//part
                    p=q
                    r=r+1
                end do
                n=len(name)
                if (n==0.or.identifier(name)/=n) then
                    call fail('unsupported macro replacement in continued identifier')
                    return
                end if
                if (is(piece(lo(t),hi(t),hash(t)),name)) then
                    fragments(f)=piece(lo(t),hi(t),hash(t))
                else
                    h=0
                    do p=1,n
                        code=iachar(name(p:p))
                        if (code>=65.and.code<=90) code=code+32
                        h=ieor(ishftc(h,5),code)
                    end do
                    call reserve(n)
                    view%text(used+1:used+n)=transfer(name,[' '])
                    fragments(f)=piece(used,used+n,merge(h,1,h/=0))
                    used=used+n
                end if
            end do
        end subroutine

        integer function split_index(token) result(f)
            type(piece), intent(in) :: token
            integer :: a,b
            f=0
            if (.not.allocated(starts).or.token%hash==0) return
            a=1
            b=size(starts)
            do while(a<=b)
                f=(a+b)/2
                if (starts(f)==token%lo) return
                if (starts(f)<token%lo) then
                    a=f+1
                else
                    b=f-1
                end if
            end do
            f=0
        end function

        subroutine reserve(m)
            integer, intent(in) :: m
            character, allocatable :: larger(:)
            if (used+m<=size(view%text)) return
            allocate(larger(used+max(m,4096,used/4)))
            larger(:used)=view%text(:used)
            call move_alloc(larger,view%text)
        end subroutine

        subroutine fail(message)
            character(*), intent(in) :: message
            if (ok) write(error_unit,'(a,i0,a)') path//': byte ',where,': '//message
            ok=.false.
        end subroutine

        subroutine append(dest,items)
            type(sequence), intent(inout) :: dest
            type(piece), intent(in) :: items(:)
            type(piece), allocatable :: larger(:)
            integer :: n
            if (.not.ok.or.size(items)==0) return
            budget=budget-size(items)
            if (budget<0) then
                call fail('macro expansion exceeds token limit')
                return
            end if
            n=dest%n+size(items)
            if (.not.allocated(dest%tokens)) allocate(dest%tokens(max(8,n)))
            if (n>size(dest%tokens)) then
                allocate(larger(max(n,2*size(dest%tokens))))
                larger(:dest%n)=dest%tokens(:dest%n)
                call move_alloc(larger,dest%tokens)
            end if
            dest%tokens(dest%n+1:n)=items
            dest%n=n
        end subroutine

        logical function is(token,key)
            type(piece), intent(in) :: token
            character(*), intent(in) :: key
            integer :: p
            is=.false.
            if (token%hi-token%lo/=len(key)) return
            do p=1,len(key)
                if (view%text(token%lo+p)/=key(p:p)) return
            end do
            is=.true.
        end function

        integer function lookup(token) result(idx)
            type(piece), intent(in) :: token
            idx=0
            if (token%hash==0.or.epoch==0) return
            idx=work%buckets(modulo(token%hash,size(work%buckets)))
            do while(idx>0)
                if (is(token,history%entries(idx)%item%name)) then
                    idx=visible(idx)
                    if (idx/=0) then
                        if (defs(idx)%busy) idx=0
                    end if
                    return
                end if
                idx=work%names(idx)%next
            end do
        end function

        ! Join two identifier fragments into a fresh spelling. Never
        ! borrow an argument's physical range for the generated name.
        subroutine join_name(left,right)
            type(piece), intent(inout) :: left
            type(piece), intent(in) :: right
            integer :: a,b,n,h,k
            a=left%hi-left%lo
            b=right%hi-right%lo
            if (a>join_budget.or.b>join_budget-a) then
                call fail('macro concatenation exceeds byte limit')
                return
            end if
            n=a+b
            join_budget=join_budget-n
            call reserve(n)
            view%text(used+1:used+a)=view%text(left%lo+1:left%hi)
            view%text(used+a+1:used+n)=view%text(right%lo+1:right%hi)
            h=0
            do k=used+1,used+n
                select case(view%text(k))
                case ('a':'z','A':'Z','_','0':'9')
                case default
                    call fail('unsupported token paste (expected identifier fragments)')
                    return
                end select
                h=ieor(ishftc(h,5),folded_code(view%text(k)))
            end do
            if (left%hash==0) then
                if (any(view%text(used+1:used+n)<'0'.or.view%text(used+1:used+n)>'9')) then
                    call fail('invalid pasted identifier')
                    return
                end if
                h=0
            else if (h==0) then
                h=1
            end if
            left=piece(used,used+n,h)
            used=used+n
            opaque=.true.
        end subroutine

        subroutine compile(idx)
            integer, intent(in) :: idx
            integer :: p,m,n,x,counts(4),k,j
            integer, allocatable :: markers(:)
            character :: quote
            integer, allocatable :: a(:),b(:),keys(:),bounds(:),ev(:),cand(:),ends(:)
            integer(int8), allocatable :: kinds(:)
            logical :: parsed
            if (allocated(defs(idx)%body)) return
            defs(idx)%touched=work%touched
            work%touched=idx
            associate(macro=>history%entries(idx)%item,d=>defs(idx))
                p=1
                if (macro%function_like) then
                    call arguments(macro%replacement,p,d%params,parsed)
                    if (.not.parsed) then
                        call fail('invalid parameter list for '//macro%name)
                        return
                    end if
                    do x=1,size(d%params)
                        associate(name=>d%params(x)%text)
                            if (identifier(name)/=len(name).or.len(name)==0) then
                                call fail('unsupported parameter in '//macro%name)
                                return
                            end if
                        end associate
                    end do
                end if
                m=len(macro%replacement)-p+1
                if (m==0) then
                    allocate(d%body(0))
                    return
                end if
                call reserve(m)
                view%text(used+1:used+m)=transfer(macro%replacement(p:),[' '])
                ! Keep ## out of the Fortran lexer. Remember its byte
                ! position so it can be attached to the right operand.
                k=0
                if (history%cpp_mode=='paste'.and.index(macro%replacement(p:),'##')/=0) then
                    allocate(markers(m/2))
                    quote=' '
                    j=1
                    do while(j<m)
                        if (quote/=' ') then
                            if (view%text(used+j)==quote) quote=' '
                        else if (view%text(used+j)=='"'.or.view%text(used+j)=="'") then
                            quote=view%text(used+j)
                        else if (all(view%text(used+j:used+j+1)=='#')) then
                            k=k+1
                            markers(k)=j
                            view%text(used+j:used+j+1)=' '
                            j=j+1
                        end if
                        j=j+1
                    end do
                end if
                allocate(a(m),b(m),keys(m),bounds(m+1),ev(m),cand(m),ends(2*m+1),kinds(2*m+1))
                call index_source(view%text(used+1:used+m),a,b,bounds,keys,ev,cand,ends,kinds,counts)
                if (counts(1)<0.or.counts(2)>1) then
                    call fail('unsupported replacement for '//macro%name)
                    return
                end if
                if (any(kinds(:counts(4))==directive).or.any(kinds(:counts(4))==separator)) then
                    call fail('unsupported replacement for '//macro%name)
                    return
                end if
                n=counts(1)
                allocate(d%body(n))
                d%body%lo=used+a(:n)
                d%body%hi=used+b(:n)
                d%body%hash=keys(:n)
                if (k>0) then
                    allocate(d%paste(n),source=.false.)
                    x=1
                    do j=1,k
                        do while(x<=n)
                            if (a(x)>=markers(j)) exit
                            x=x+1
                        end do
                        if (x<2.or.x>n) then
                            call fail('missing paste operand in '//macro%name)
                            return
                        end if
                        if (d%paste(x)) then
                            call fail('missing paste operand in '//macro%name)
                            return
                        end if
                        d%paste(x)=.true.
                    end do
                end if
                used=used+m
            end associate
        end subroutine

        recursive subroutine expand(tokens,dest,depth)
            type(piece), intent(in) :: tokens(:)
            type(sequence), intent(inout) :: dest
            integer, intent(in) :: depth
            type(invocation), allocatable :: more(:)
            integer :: pos,start,idx,begin,left,run,f
            if (depth>64) call fail('macro expansion exceeds nesting limit')
            if (.not.ok) return
            pos=1
            run=1
            do while(pos<=size(tokens))
                start=pos
                f=split_index(tokens(pos))
                idx=0
                if (f==0) idx=lookup(tokens(pos))
                pos=pos+1
                if (idx==0.and.f==0) cycle
                if (depth==0) then
                    where=tokens(start)%lo
                    opaque=.false.
                end if
                if (idx/=0) then
                    if (history%entries(idx)%item%function_like) then
                        if (pos>size(tokens)) cycle
                        if (.not.is(tokens(pos),'(')) cycle
                    end if
                end if
                call append(dest,tokens(run:start-1))
                begin=dest%n+1
                if (idx==0) then
                    call append(dest,fragments(f:f))
                    if (fragments(f)%lo==tokens(start)%lo.or.depth>0) then
                        run=pos
                        cycle
                    end if
                else
                    call invoke(idx,tokens,pos,dest,depth)
                end if
                if (.not.ok) return
                if (depth==0) then
                    left=tokens(start)%lo
                    if (view%count==size(view%expansions)) then
                        allocate(more(2*view%count))
                        more(:view%count)=view%expansions
                        call move_alloc(more,view%expansions)
                    end if
                    view%count=view%count+1
                    view%expansions(view%count)=invocation(s,left,tokens(pos-1)%hi,begin,dest%n,opaque)
                end if
                run=pos
            end do
            call append(dest,tokens(run:))
        end subroutine

        recursive subroutine invoke(idx,tokens,pos,dest,depth)
            integer, intent(in) :: idx,depth
            type(piece), intent(in) :: tokens(:)
            integer, intent(inout) :: pos
            type(sequence), intent(inout) :: dest
            type(sequence) :: substituted
            integer :: prior,alias
            if (depth>64) call fail('macro expansion exceeds nesting limit')
            if (.not.ok) return
            call compile(idx)
            if (.not.ok) return
            prior=dest%n
            if (allocated(defs(idx)%params).or.allocated(defs(idx)%paste)) then
                ! Traditional CPP can substitute parameters inside quotes.
                ! Propagate spelling sensitivity through aliases and nested calls.
                if (scan(history%entries(idx)%item%replacement,'''#"')/=0) opaque=.true.
                call substitute(idx,tokens,pos,substituted,depth)
                if (.not.ok) return
                defs(idx)%busy=.true.
                if (substituted%njoin>0) then
                    call traditional(substituted,dest,depth+1)
                else if (substituted%n>0) then
                    call expand(substituted%tokens(:substituted%n),dest,depth+1)
                end if
            else
                defs(idx)%busy=.true.
                call expand(defs(idx)%body,dest,depth+1)
            end if
            ! A replacement can end with the function name while its
            ! parentheses still belong to the caller's input stream.
            if (ok.and.dest%n>prior.and.pos<=size(tokens)) then
                if (is(tokens(pos),'(')) then
                    alias=0
                    if (split_index(dest%tokens(dest%n))==0) alias=lookup(dest%tokens(dest%n))
                    if (alias>0) then
                        if (history%entries(alias)%item%function_like) then
                            dest%n=dest%n-1
                            call invoke(alias,tokens,pos,dest,depth+1)
                        end if
                    end if
                end if
            end if
            defs(idx)%busy=.false.
        end subroutine

        ! Traditional CPP writes the expansion of a call directly against
        ! the following text. Each side is rescanned independently; the
        ! resulting Fortran identifier is not a fresh macro invocation.
        recursive subroutine traditional(body,dest,depth)
            type(sequence), intent(in) :: body
            type(sequence), intent(inout) :: dest
            integer, intent(in) :: depth
            type(sequence) :: part
            integer :: a,b,k,prior
            prior=dest%n
            a=1
            do k=1,body%njoin+1
                b=body%n
                if (k<=body%njoin) b=body%joins(k)
                part%n=0
                call expand(body%tokens(a:b),part,depth)
                if (.not.ok) return
                if (part%n>0) then
                    if (dest%n>prior.and.k>1) then
                        call join_name(dest%tokens(dest%n),part%tokens(1))
                        if (.not.ok) return
                        call append(dest,part%tokens(2:part%n))
                    else
                        call append(dest,part%tokens(:part%n))
                    end if
                end if
                a=b+1
            end do
        end subroutine

        subroutine emit(body,items,paste,empty)
            type(sequence), intent(inout) :: body
            type(piece), intent(in) :: items(:)
            logical, intent(in) :: paste
            logical, intent(inout) :: empty
            ! An empty actual next to ## is a placemarker. In a chain
            ! it must not consume a token preceding the chain.
            if (size(items)==0) then
                if (.not.paste) empty=.true.
                return
            end if
            if (paste.and..not.empty) then
                call join_name(body%tokens(body%n),items(1))
                if (.not.ok) return
                call append(body,items(2:))
            else
                call append(body,items)
            end if
            empty=.false.
        end subroutine

        recursive subroutine substitute(idx,tokens,pos,body,depth)
            integer, intent(in) :: idx,depth
            type(piece), intent(in) :: tokens(:)
            integer, intent(inout) :: pos
            type(sequence), intent(out) :: body
            type(sequence), allocatable :: values(:)
            integer, allocatable :: first_arg(:),last_arg(:)
            logical, allocatable :: expanded(:)
            logical :: raw,paste,empty,adjacent
            integer :: n,level,start,p,q,count
            count=0
            if (allocated(defs(idx)%params)) count=size(defs(idx)%params)
            allocate(values(count),first_arg(count),last_arg(count),expanded(count))
            expanded=.false.
            level=0
            n=0
            if (allocated(defs(idx)%params)) then
                level=1
                pos=pos+1
            end if
            start=pos
            do while(level>0.and.pos<=size(tokens))
                associate(t=>tokens(pos))
                    if (is(t,'(').or.is(t,'[').or.is(t,'(/')) level=level+1
                    if (is(t,')').or.is(t,']').or.is(t,'/)')) level=level-1
                    if (level==0.or.(level==1.and.is(t,','))) then
                        if (level==0.and.start==pos.and.n==0.and.size(values)==0) exit
                        n=n+1
                        if (n>size(values)) exit
                        first_arg(n)=start
                        last_arg(n)=pos-1
                        ! Only ## needs the original tokens. Preserve the
                        ! usual eager checks even for discarded arguments.
                        if (.not.allocated(defs(idx)%paste)) then
                            call expand(tokens(start:pos-1),values(n),depth+1)
                            if (.not.ok) return
                            expanded(n)=.true.
                        end if
                        if (level==0) exit
                        start=pos+1
                    end if
                end associate
                pos=pos+1
            end do
            if (level/=0.or.n/=size(values)) then
                call fail('invalid arguments for '//history%entries(idx)%item%name)
                return
            end if
            if (allocated(defs(idx)%params)) pos=pos+1
            empty=.true.
            associate(d=>defs(idx))
                parts: do p=1,size(d%body)
                    if (.not.ok) return
                    paste=.false.
                    raw=.false.
                    if (allocated(d%paste)) then
                        paste=d%paste(p)
                        raw=paste
                        if (p<size(d%body)) raw=raw.or.d%paste(p+1)
                    end if
                    adjacent=.false.
                    if (history%cpp_mode=='traditional'.and.p>1.and.level==0) then
                        adjacent=d%body(p-1)%hi==d%body(p)%lo.and.is(d%body(p-1),')').and.d%body(p)%hash/=0
                    end if
                    if (is(d%body(p),'(')) level=level+1
                    if (is(d%body(p),')')) level=level-1
                    if (adjacent) then
                        if (.not.allocated(body%joins)) allocate(body%joins(size(d%body)))
                        body%njoin=body%njoin+1
                        body%joins(body%njoin)=body%n
                    end if
                    do q=1,n
                        if (.not.is(d%body(p),d%params(q)%text)) cycle
                        if (adjacent.and.first_arg(q)<=last_arg(q)) then
                            ! Forwarded arguments can have a different
                            ! spelling buffer from the enclosing comma.
                            start=tokens(first_arg(q))%lo
                            if (start>0.and.start<size(text)) then
                                if (index(' '//achar(9),view%text(start))/=0) body%njoin=body%njoin-1
                            end if
                        end if
                        if (raw) then
                            call emit(body,tokens(first_arg(q):last_arg(q)),paste,empty)
                        else
                            if (.not.expanded(q)) then
                                call expand(tokens(first_arg(q):last_arg(q)),values(q),depth+1)
                                if (.not.ok) return
                                expanded(q)=.true.
                            end if
                            if (values(q)%n>0) call append(body,values(q)%tokens(:values(q)%n))
                            empty=values(q)%n==0
                        end if
                        cycle parts
                    end do
                    call emit(body,d%body(p:p),paste,empty)
                end do parts
            end associate
        end subroutine
    end subroutine
end module
