! Unified patches from a verified edit batch. Unchanged complete lines
! are anchors: their new offsets follow directly from the byte edits.
! This needs no line matching heuristic, even for repeated source lines.
module source_diff
    use source_edits, only: edit, verify_edits
    implicit none
    private
    public :: write_diff
    integer, parameter :: context=3
    type block
        integer :: a,b,x,y  ! Half-open line ranges in original and output.
    end type
contains
    ! GNU patch treats whitespace as a timestamp separator. Quote the
    ! entire name using git-style escapes, or fail before emitting bytes.
    function patch_name(path) result(name)
        character(*), intent(in) :: path
        character(:), allocatable :: name
        character, parameter :: slash=achar(92)
        character(2*len(path)+2) :: buffer
        integer :: i,n
        logical :: quote
        name=''
        quote=.false.
        n=1
        buffer(1:1)='"'
        do i=1,len(path)
            select case(path(i:i))
            case ('"',slash,achar(9))
                quote=.true.
                n=n+1
                buffer(n:n)=slash
            case (' ')
                quote=.true.
            case default
                if (iachar(path(i:i))<32.or.iachar(path(i:i))==127) return
            end select
            n=n+1
            buffer(n:n)=merge('t',path(i:i),path(i:i)==achar(9))
        end do
        if (quote) then
            name=buffer(:n)//'"'
        else
            name=path
        end if
    end function

    subroutine write_diff(unit,path,text,changes,output,ok)
        integer, intent(in) :: unit
        character(*), intent(in) :: path
        character, intent(in) :: text(:),output(:)
        type(edit), intent(in) :: changes(:)
        logical, intent(out) :: ok
        integer, allocatable :: old(:),new(:)
        type(block), allocatable :: runs(:)
        character(:), allocatable :: name
        integer :: i,j,k,n,m,left,right,delta,prior,after,used,first,last,a,b,x,y

        ok=verify_edits(text,changes,output)
        if (.not.ok.or.size(changes)==0) return
        name=patch_name(path)
        ok=len(name)>0
        if (.not.ok) return
        call line_ends(text,old)
        call line_ends(output,new)
        n=ubound(old,1)
        m=ubound(new,1)
        allocate(runs(size(changes)))
        used=0
        prior=0
        after=0
        j=1
        k=1
        delta=0
        do i=1,n
            left=old(i-1)
            right=old(i)
            do while(k<=size(changes))
                associate(e=>changes(k))
                    if (e%last>left) exit
                    delta=delta+e%first+len(e%replacement)-e%last
                end associate
                k=k+1
            end do
            if (k<=size(changes)) then
                if (changes(k)%first<right) cycle
            end if
            do while(j<=m)
                if (new(j-1)>=left+delta) exit
                j=j+1
            end do
            if (j>m) exit
            ! An insertion at a boundary may have joined a line to its
            ! neighbor. Both ends must still be line boundaries.
            if (new(j-1)/=left+delta.or.new(j)/=right+delta) cycle
            call record(i-1,j-1)
            prior=i
            after=j
            j=j+1
        end do
        call record(n,m)
        if (used==0) return
        write(unit,'(a)') '--- '//name,'+++ '//name
        first=1
        do while(first<=used)
            last=first
            do while(last<used)
                if (runs(last+1)%a-runs(last)%b>2*context) exit
                last=last+1
            end do
            a=max(0,runs(first)%a-context)
            x=max(0,runs(first)%x-context)
            b=min(n,runs(last)%b+context)
            y=min(m,runs(last)%y+context)
            ! An empty range refers to the line before the insertion.
            write(unit,'(a,i0,a,i0,a,i0,a,i0,a)') '@@ -',a+merge(1,0,b>a),',',b-a, &
                ' +',x+merge(1,0,y>x),',',y-x,' @@'
            do k=first,last
                associate(r=>runs(k))
                    call emit(' ',text,old,a,r%a)
                    call emit('-',text,old,r%a,r%b)
                    call emit('+',output,new,r%x,r%y)
                    a=r%b
                end associate
            end do
            call emit(' ',text,old,a,b)
            first=last+1
        end do
    contains
        subroutine record(stop_old,stop_new)
            integer, intent(in) :: stop_old,stop_new
            integer :: l,r,u,v
            if (prior==stop_old.and.after==stop_new) return
            l=prior
            r=stop_old
            u=after
            v=stop_new
            ! A whole-span replacement may retain identical edge lines.
            do while(l<r.and.u<v)
                if (.not.same(l+1,u+1)) exit
                l=l+1
                u=u+1
            end do
            do while(l<r.and.u<v)
                if (.not.same(r,v)) exit
                r=r-1
                v=v-1
            end do
            if (l==r.and.u==v) return
            used=used+1
            runs(used)=block(l,r,u,v)
        end subroutine

        logical function same(l,r)
            integer, intent(in) :: l,r
            same=old(l)-old(l-1)==new(r)-new(r-1)
            if (same) same=all(text(old(l-1)+1:old(l))==output(new(r-1)+1:new(r)))
        end function

        subroutine emit(prefix,bytes,ends,begin,finish)
            character, intent(in) :: prefix,bytes(:)
            integer, intent(in) :: ends(0:),begin,finish
            integer :: line,p,q
            do line=begin+1,finish
                p=ends(line-1)+1
                q=ends(line)
                if (bytes(q)==achar(10)) then
                    write(unit,'(2a)') prefix,transfer(bytes(p:q-1),repeat(' ',q-p))
                else
                    write(unit,'(2a)') prefix,transfer(bytes(p:q),repeat(' ',q-p+1))
                    write(unit,'(a)') achar(92)//' No newline at end of file'
                end if
            end do
        end subroutine
    end subroutine

    ! Patch records are LF-delimited. A CR in CRLF is source data.
    subroutine line_ends(bytes,ends)
        character, intent(in) :: bytes(:)
        integer, allocatable, intent(out) :: ends(:)
        integer :: i,n,j
        n=count(bytes==achar(10))
        if (size(bytes)>0) then
            if (bytes(size(bytes))/=achar(10)) n=n+1
        end if
        allocate(ends(0:n))
        ends(0)=0
        j=0
        do i=1,size(bytes)
            if (bytes(i)/=achar(10)) cycle
            j=j+1
            ends(j)=i
        end do
        ends(n)=size(bytes)
    end subroutine
end module
