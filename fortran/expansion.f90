! A second token stream for analysis. Original byte offsets and lexemes never
! change. Each replacement body is scanned once per environment in which it
! is used. Arguments and repeated tokens reference existing spellings.
module expansion
    use iso_fortran_env, only: int8, error_unit
    use bulk_scanner, only: index_source, outline, directive, separator
    use preprocessing, only: macro_table
    use conditions, only: argument, arguments, identifier
    use syntax, only: unit, collect_units
    implicit none
    private
    public :: semantic_source, expand_source

    type invocation
        integer :: statement, left, right, first, last
    end type
    type semantic_source
        ! Logical spellings precede macro bodies. source_lo/source_hi
        ! always address the original file, including continuation gaps.
        character, allocatable :: text(:)
        integer, allocatable :: lo(:),hi(:),hash(:),stmt(:),candidate(:)
        type(unit), allocatable :: units(:)
        integer, allocatable :: source_lo(:),source_hi(:)
        type(invocation), allocatable :: expansions(:)
        integer :: count=0
    contains
        procedure :: expanded_statement
        procedure :: token_at
    end type
    type piece
        integer :: lo,hi,hash
    end type
    type sequence
        type(piece), allocatable :: tokens(:)
        integer :: n=0
    end type
    type definition
        type(argument), allocatable :: params(:)
        type(piece), allocatable :: body(:)
        logical :: busy=.false.
        integer :: next=0
    end type
contains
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

    ! Map a source name to a semantic token for lookup, never for editing.
    ! Invocation ranges are ordered, even when substitutions duplicate or
    ! reorder arguments. An argument retains its original spelling offset.
    ! Accept a replacement as an alias only for a one-token expansion.
    integer function token_at(self,s,left,right) result(token)
        class(semantic_source), intent(in) :: self
        integer, intent(in) :: s,left,right
        integer :: k,last
        token=0
        last=self%stmt(s+1)
        do k=self%stmt(s)+1,last
            if (self%source_lo(k)>left) return
            if (self%source_hi(k)<=left) cycle
            if (self%lo(k)==left) then
                token=k
                return
            end if
            if (self%source_lo(k)==left.and.self%source_hi(k)==right) then
                if (k<last) then
                    if (self%source_lo(k+1)==left) return
                end if
                token=k
                return
            end if
        end do
    end function

    subroutine expand_source(path,text,lo,hi,hash,stmt,history,view,ok,physical_hi)
        character(*), intent(in) :: path
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),hash(:),stmt(:)
        integer, optional, intent(in) :: physical_hi(:)
        class(macro_table), intent(in) :: history
        type(semantic_source), intent(out) :: view
        logical, intent(out) :: ok
        type(definition), allocatable :: defs(:)
        type(sequence) :: output
        type(piece), allocatable :: input(:)
        integer, allocatable :: events(:)
        integer :: buckets(0:1023),epoch,used,s,nt,ns,i,j,k,h,code,first,last,ne,budget,where

        nt=stmt(size(stmt))
        ns=size(stmt)-1
        used=size(text)
        allocate(view%text(used),view%stmt(ns+1),view%expansions(16))
        view%text=text
        allocate(input(nt),output%tokens(max(nt,16)))
        input%lo=lo(:nt)
        input%hi=hi(:nt)
        input%hash=hash(:nt)
        epoch=0
        buckets=0
        ok=.true.
        do s=1,ns
            first=stmt(s)+1
            last=stmt(s+1)
            where=lo(first)
            view%stmt(s)=output%n
            budget=1048576
            ! A directive may even occur between continuation lines.
            do while(first<=last)
                do while(epoch<history%used)
                    if (history%entries(epoch+1)%offset>lo(first)) exit
                    epoch=epoch+1
                    buckets=0
                    if (allocated(defs)) deallocate(defs)
                    associate(env=>history%entries(epoch)%env)
                        allocate(defs(env%used))
                        do i=1,env%used
                            h=0
                            do j=1,len(env%items(i)%name)
                                code=iachar(env%items(i)%name(j:j))
                                if (code>=65.and.code<=90) code=code+32
                                h=ieor(ishftc(h,5),code)
                            end do
                            k=iand(merge(h,1,h/=0),ubound(buckets,1))
                            defs(i)%next=buckets(k)
                            buckets(k)=i
                        end do
                    end associate
                end do
                j=last
                if (epoch<history%used) then
                    do while(j>first)
                        if (lo(j)<history%entries(epoch+1)%offset) exit
                        j=j-1
                    end do
                end if
                call expand(input(first:j),output,0)
                if (.not.ok) return
                first=j+1
            end do
        end do
        nt=output%n
        view%stmt(ns+1)=nt
        allocate(view%lo(nt),view%hi(nt),view%hash(nt),view%source_lo(nt),view%source_hi(nt))
        view%lo=output%tokens(:nt)%lo
        view%hi=output%tokens(:nt)%hi
        view%hash=output%tokens(:nt)%hash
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
        end if
        allocate(events(ns),view%candidate(ns))
        call outline(view%text,view%lo,view%hi,view%stmt,events,view%candidate,ne)
        call collect_units(view%text,view%lo,view%hi,view%stmt,events(:ne),view%units)
    contains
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
            if (token%hash==0) return
            idx=buckets(iand(token%hash,ubound(buckets,1)))
            do while(idx>0)
                if (is(token,history%entries(epoch)%env%items(idx)%name)) then
                    if (defs(idx)%busy) idx=0
                    return
                end if
                idx=defs(idx)%next
            end do
        end function

        subroutine compile(idx)
            integer, intent(in) :: idx
            integer :: p,m,n,x,counts(4)
            integer, allocatable :: a(:),b(:),keys(:),bounds(:),ev(:),cand(:),ends(:)
            integer(int8), allocatable :: kinds(:)
            character, allocatable :: larger(:)
            logical :: parsed
            if (allocated(defs(idx)%body)) return
            associate(macro=>history%entries(epoch)%env%items(idx),d=>defs(idx))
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
                if (used+m>size(view%text)) then
                    allocate(larger(used+max(m,4096,used/4)))
                    larger(:used)=view%text(:used)
                    call move_alloc(larger,view%text)
                end if
                view%text(used+1:used+m)=transfer(macro%replacement(p:),[' '])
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
                used=used+m
            end associate
        end subroutine

        recursive subroutine expand(tokens,dest,depth)
            type(piece), intent(in) :: tokens(:)
            type(sequence), intent(inout) :: dest
            integer, intent(in) :: depth
            type(invocation), allocatable :: more(:)
            integer :: pos,start,idx,begin,left,run
            if (depth>64) call fail('macro expansion exceeds nesting limit')
            if (.not.ok) return
            pos=1
            run=1
            do while(pos<=size(tokens))
                start=pos
                idx=lookup(tokens(pos))
                pos=pos+1
                if (idx==0) cycle
                if (depth==0) where=tokens(start)%lo
                if (history%entries(epoch)%env%items(idx)%function_like) then
                    if (pos>size(tokens)) cycle
                    if (.not.is(tokens(pos),'(')) cycle
                end if
                call append(dest,tokens(run:start-1))
                begin=dest%n+1
                call invoke(idx,tokens,pos,dest,depth)
                if (.not.ok) return
                if (depth==0) then
                    left=tokens(start)%lo
                    if (view%count==size(view%expansions)) then
                        allocate(more(2*view%count))
                        more(:view%count)=view%expansions
                        call move_alloc(more,view%expansions)
                    end if
                    view%count=view%count+1
                    view%expansions(view%count)=invocation(s,left,tokens(pos-1)%hi,begin,dest%n)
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
            if (allocated(defs(idx)%params)) then
                call substitute(idx,tokens,pos,substituted,depth)
                if (.not.ok) return
                defs(idx)%busy=.true.
                if (substituted%n>0) call expand(substituted%tokens(:substituted%n),dest,depth+1)
            else
                defs(idx)%busy=.true.
                call expand(defs(idx)%body,dest,depth+1)
            end if
            ! A replacement can end with the function name while its
            ! parentheses still belong to the caller's input stream.
            if (ok.and.dest%n>prior.and.pos<=size(tokens)) then
                if (is(tokens(pos),'(')) then
                    alias=lookup(dest%tokens(dest%n))
                    if (alias>0) then
                        if (history%entries(epoch)%env%items(alias)%function_like) then
                            dest%n=dest%n-1
                            call invoke(alias,tokens,pos,dest,depth+1)
                        end if
                    end if
                end if
            end if
            defs(idx)%busy=.false.
        end subroutine

        recursive subroutine substitute(idx,tokens,pos,body,depth)
            integer, intent(in) :: idx,depth
            type(piece), intent(in) :: tokens(:)
            integer, intent(inout) :: pos
            type(sequence), intent(out) :: body
            type(sequence), allocatable :: values(:)
            integer :: n,level,start,p,q
            allocate(values(size(defs(idx)%params)))
            level=1
            n=0
            pos=pos+1
            start=pos
            do while(pos<=size(tokens))
                associate(t=>tokens(pos))
                    if (is(t,'(').or.is(t,'[').or.is(t,'(/')) level=level+1
                    if (is(t,')').or.is(t,']').or.is(t,'/)')) level=level-1
                    if (level==0.or.(level==1.and.is(t,','))) then
                        if (level==0.and.start==pos.and.n==0.and.size(values)==0) exit
                        n=n+1
                        if (n>size(values)) exit
                        call expand(tokens(start:pos-1),values(n),depth+1)
                        if (.not.ok) return
                        if (level==0) exit
                        start=pos+1
                    end if
                end associate
                pos=pos+1
            end do
            if (level/=0.or.n/=size(values)) then
                call fail('invalid arguments for '//history%entries(epoch)%env%items(idx)%name)
                return
            end if
            pos=pos+1
            associate(d=>defs(idx))
                parts: do p=1,size(d%body)
                    do q=1,n
                        if (.not.is(d%body(p),d%params(q)%text)) cycle
                        if (values(q)%n>0) call append(body,values(q)%tokens(:values(q)%n))
                        cycle parts
                    end do
                    call append(body,d%body(p:p))
                end do parts
            end associate
        end subroutine
    end subroutine
end module
