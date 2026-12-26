! Index macro versions and lazily tokenize each visible replacement once per view.
module macro_definitions
    use iso_fortran_env, only: int8
    use bulk_scanner, only: index_source, directive, separator
    use macro_records, only: macro_table, snapshot_id, initial_snapshot, cpp_paste
    use semantic_views, only: semantic_source, name_hash
    use conditions, only: argument, arguments, identifier
    implicit none
    private
    public :: piece, definition, expansion_workspace, prepare, lookup, lookup_name, compile, reserve, matches

    type piece
        integer :: lo,hi,hash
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
    ! The caller owns work. The borrowed definitions remain valid until
    ! the next prepare; compiling a body only changes an individual entry.
    subroutine prepare(work,history,defs)
        type(expansion_workspace), target, intent(inout) :: work
        type(definition), contiguous, pointer, intent(out) :: defs(:)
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
                defs => work%defs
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
        defs => work%defs
    end subroutine

    integer function visible(work,history,epoch,k) result(idx)
        type(expansion_workspace), intent(in) :: work
        class(macro_table), intent(in) :: history
        integer, intent(in) :: epoch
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

    logical function matches(view,token,key)
        type(semantic_source), intent(in) :: view
        type(piece), intent(in) :: token
        character(*), intent(in) :: key
        integer :: p
        matches=.false.
        if (token%hi-token%lo/=len(key)) return
        do p=1,len(key)
            if (view%text(token%lo+p)/=key(p:p)) return
        end do
        matches=.true.
    end function

    integer function lookup(work,history,epoch,view,token) result(idx)
        type(expansion_workspace), intent(in) :: work
        class(macro_table), intent(in) :: history
        integer, intent(in) :: epoch
        type(semantic_source), intent(in) :: view
        type(piece), intent(in) :: token
        idx=0
        if (token%hash==0.or.epoch==0) return
        idx=work%buckets(modulo(token%hash,size(work%buckets)))
        do while(idx>0)
            if (matches(view,token,history%entries(idx)%item%name)) then
                idx=visible(work,history,epoch,idx)
                if (idx/=0) then
                    if (work%defs(idx)%busy) idx=0
                end if
                return
            end if
            idx=work%names(idx)%next
        end do
    end function

    ! Fragment spellings are temporary strings, not ranges in the view.
    integer function lookup_name(work,history,epoch,name) result(idx)
        type(expansion_workspace), intent(in) :: work
        class(macro_table), intent(in) :: history
        integer, intent(in) :: epoch
        character(*), intent(in) :: name
        idx = work%buckets(modulo(name_hash(name),size(work%buckets)))
        do while (idx /= 0)
            if (history%entries(idx)%item%name == name) then
                idx = visible(work,history,epoch,idx)
                return
            end if
            idx = work%names(idx)%next
        end do
    end function

    subroutine reserve(view,used,m)
        type(semantic_source), intent(inout) :: view
        integer, intent(in) :: used
        integer, intent(in) :: m
        character, allocatable :: larger(:)
        if (used+m<=size(view%text)) return
        allocate(larger(used+max(m,4096,used/4)))
        larger(:used)=view%text(:used)
        call move_alloc(larger,view%text)
    end subroutine

    subroutine compile(work,history,idx,view,used,error)
        type(expansion_workspace), intent(inout) :: work
        class(macro_table), intent(in) :: history
        type(semantic_source), intent(inout) :: view
        integer, intent(inout) :: used
        character(:), allocatable, intent(out) :: error
        integer, intent(in) :: idx
        integer :: p,m,n,x,counts(4),k,j
        integer, allocatable :: markers(:)
        character :: quote
        integer, allocatable :: a(:),b(:),keys(:),bounds(:),ev(:),cand(:),ends(:)
        integer(int8), allocatable :: kinds(:)
        logical :: parsed
        if (allocated(work%defs(idx)%body)) return
        work%defs(idx)%touched=work%touched
        work%touched=idx
        associate(macro=>history%entries(idx)%item,d=>work%defs(idx))
            p=1
            if (macro%function_like) then
                call arguments(macro%replacement,p,d%params,parsed)
                if (.not.parsed) then
                    error = 'invalid parameter list for '//macro%name
                    return
                end if
                do x=1,size(d%params)
                    associate(name=>d%params(x)%text)
                        if (identifier(name)/=len(name).or.len(name)==0) then
                            error = 'unsupported parameter in '//macro%name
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
            call reserve(view,used,m)
            view%text(used+1:used+m)=transfer(macro%replacement(p:),[' '])
            ! Keep ## out of the Fortran lexer. Remember its byte
            ! position so it can be attached to the right operand.
            k=0
            if (history%cpp_mode==cpp_paste.and.index(macro%replacement(p:),'##')/=0) then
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
                error = 'unsupported replacement for '//macro%name
                return
            end if
            if (any(kinds(:counts(4))==directive).or.any(kinds(:counts(4))==separator)) then
                error = 'unsupported replacement for '//macro%name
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
                        error = 'missing paste operand in '//macro%name
                        return
                    end if
                    if (d%paste(x)) then
                        error = 'missing paste operand in '//macro%name
                        return
                    end if
                    d%paste(x)=.true.
                end do
            end if
            used=used+m
        end associate
    end subroutine
end module macro_definitions
