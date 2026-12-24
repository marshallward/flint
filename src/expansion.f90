! A second token stream for analysis. Original byte offsets and lexemes never
! change. Each replacement body is scanned once per definition, and its
! references are resolved at use. Arguments and repeated tokens share spellings.
module expansion
    use iso_fortran_env, only: int8, error_unit
    use bulk_scanner, only: outline, code_token, folded_code
    use macro_records, only: macro_table, macro_timeline, cpp_traditional
    use semantic_views, only: semantic_source, invocation, occurrence_set, name_hash
    use macro_definitions, only: piece, definition, expansion_workspace, prepare, lookup, lookup_name, compile, reserve, matches
    use program_units, only: collect_units
    use conditions, only: identifier
    implicit none
    private
    public :: semantic_source, expand_source, occurrence_set, expansion_workspace, name_hash
    type sequence
        type(piece), allocatable :: tokens(:)
        integer :: n=0
        ! Boundaries after nested calls in traditional replacement text.
        integer, allocatable :: joins(:)
        integer :: njoin=0
    end type
contains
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
        call prepare(work,history,defs)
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
                            idx=lookup_name(work,history,epoch,part)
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
                if (matches(view,piece(lo(t),hi(t),hash(t)),name)) then
                    fragments(f)=piece(lo(t),hi(t),hash(t))
                else
                    h=0
                    do p=1,n
                        code=iachar(name(p:p))
                        if (code>=65.and.code<=90) code=code+32
                        h=ieor(ishftc(h,5),code)
                    end do
                    call reserve(view,used,n)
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
            call reserve(view,used,n)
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
                if (f==0) idx=lookup(work,history,epoch,view,tokens(pos))
                pos=pos+1
                if (idx==0.and.f==0) cycle
                if (depth==0) then
                    where=tokens(start)%lo
                    opaque=.false.
                end if
                if (idx/=0) then
                    if (history%entries(idx)%item%function_like) then
                        if (pos>size(tokens)) cycle
                        if (.not.matches(view,tokens(pos),'(')) cycle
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
            if (.not. allocated(defs(idx)%body)) then
                block
                    character(:), allocatable :: message
                    call compile(work,history,idx,view,used,message)
                    if (allocated(message)) then
                        call fail(message)
                        return
                    end if
                end block
            end if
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
                if (matches(view,tokens(pos),'(')) then
                    alias=0
                    if (split_index(dest%tokens(dest%n))==0) alias=lookup(work,history,epoch,view,dest%tokens(dest%n))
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
                    if (matches(view,t,'(').or.matches(view,t,'[').or.matches(view,t,'(/')) level=level+1
                    if (matches(view,t,')').or.matches(view,t,']').or.matches(view,t,'/)')) level=level-1
                    if (level==0.or.(level==1.and.matches(view,t,','))) then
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
                    if (history%cpp_mode==cpp_traditional.and.p>1.and.level==0) then
                        adjacent=d%body(p-1)%hi==d%body(p)%lo.and.matches(view,d%body(p-1),')').and.d%body(p)%hash/=0
                    end if
                    if (matches(view,d%body(p),'(')) level=level+1
                    if (matches(view,d%body(p),')')) level=level-1
                    if (adjacent) then
                        if (.not.allocated(body%joins)) allocate(body%joins(size(d%body)))
                        body%njoin=body%njoin+1
                        body%joins(body%njoin)=body%n
                    end if
                    do q=1,n
                        if (.not.matches(view,d%body(p),d%params(q)%text)) cycle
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
