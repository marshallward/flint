! Project navigation needs the statement order of a compilation unit, even
! when a procedure starts in one file and its executable part is in another.
! Build this view only for summaries. No joined offset is an edit location.
module inclusion
    use iso_fortran_env, only: error_unit
    use bulk_scanner, only: matches_key, outline, inactive_bit, newline
    use syntax, only: collect_units
    use preprocessing, only: options, macro_table, read_source
    use expansion, only: semantic_source, expansion_workspace
    use frontend, only: source_file, source_index, index_buffer
    use project, only: project_file, summarize
    implicit none
    private
    public :: source_locations, summarize_includes, include_policy

    type, abstract :: include_policy
    contains
        procedure(accept_source), deferred :: owned
    end type
    abstract interface
        logical function accept_source(self,name)
            import include_policy
            class(include_policy), intent(in) :: self
            character(*), intent(in) :: name
        end function
    end interface

    type origin
        character(:), allocatable :: path
        integer :: base
        integer, allocatable :: ends(:)
    end type
    type source_locations
        private
        type(origin), allocatable :: files(:)
        integer :: count=0
    contains
        procedure :: locate
    end type
contains
    subroutine locate(self,offset,path,line)
        class(source_locations), intent(in) :: self
        integer, intent(in) :: offset
        character(:), allocatable, intent(out) :: path
        integer, intent(out) :: line
        integer :: i,hi,mid
        i=1
        hi=self%count+1
        do while(i+1<hi)
            mid=(i+hi)/2
            if (self%files(mid)%base<=offset) then
                i=mid
            else
                hi=mid
            end if
        end do
        associate(f=>self%files(i))
            path=f%path
            line=1
            hi=size(f%ends)+1
            do while(line<hi)
                mid=(line+hi)/2
                if (f%ends(mid)<=offset-f%base) then
                    line=mid+1
                else
                    hi=mid
                end if
            end do
        end associate
    end subroutine

    logical function include_line(v,s)
        type(semantic_source), intent(in) :: v
        integer, intent(in) :: s
        integer :: t
        character :: q
        include_line=.false.
        t=v%stmt(s)+1
        if (v%stmt(s+1)/=t+1) return
        if (.not.matches_key(v%text,v%lo(t),v%hi(t),'include')) return
        q=v%text(v%lo(t+1)+1)
        if (q/='"'.and.q/="'") return
        include_line=v%hi(t+1)-v%lo(t+1)>2.and.v%text(v%hi(t+1))==q
    end function

    subroutine summarize_includes(path,source,config,policy,file,locations,ok)
        character(*), intent(in) :: path
        type(source_file), intent(in) :: source
        type(options), intent(in) :: config
        class(include_policy), intent(in) :: policy
        class(project_file), intent(out) :: file
        type(source_locations), intent(out) :: locations
        logical, intent(out) :: ok
        type(semantic_source) :: joined
        type(expansion_workspace) :: scratch
        integer, allocatable :: child(:),sibling(:),events(:),tokens(:,:),starts(:)
        character, allocatable :: text(:)
        integer :: i,j,n,nt,ns,used,physical,ne
        logical :: compose

        n=source%history%included
        allocate(locations%files(max(4,n+1)))
        physical=0
        call add_origin(path,source%index,size(source%text))
        compose=.false.
        do i=1,n
            if (policy%owned(source%history%includes(i)%path)) then
                compose=.true.
                exit
            end if
        end do
        if (.not.compose) then
            do i=1,size(source%index%view%stmt)-1
                if (.not.include_line(source%index%view,i)) cycle
                compose=.true.
                exit
            end do
        end if
        if (.not.compose) then
            call summarize(source%index%view,file,ok,history=source%history,navigation=.true.)
            return
        end if

        ! The preprocessor finishes children before their parents. Recover
        ! direct siblings in lexical order without sorting physical offsets.
        allocate(child(0:n),sibling(n),source=0)
        do i=0,n
            j=i-1
            if (i==0) j=n
            do while(j>0)
                if (i/=0) then
                    if (j<source%history%includes(i)%first_child) exit
                end if
                sibling(j)=child(i)
                child(i)=j
                j=source%history%includes(j)%first_child-1
            end do
        end do
        nt=0
        ns=0
        used=0
        allocate(tokens(4,0),starts(0),text(0))
        joined%snapshot=source%index%view%snapshot
        call joined%snapshot%add_string('included statements')
        ok=.true.
        call visit(path,source%index%view,0,0,0)
        if (.not.ok) return
        allocate(joined%stmt(ns+1),events(ns),joined%candidate(ns))
        joined%stmt(:ns)=starts(:ns)
        joined%stmt(ns+1)=nt
        joined%lo=tokens(1,:nt)
        joined%hi=tokens(2,:nt)
        joined%hash=tokens(3,:nt)
        joined%source_lo=tokens(4,:nt)
        deallocate(tokens,starts)
        call move_alloc(text,joined%text)
        call outline(joined%text,joined%lo,joined%hi,joined%stmt,events,joined%candidate,ne)
        call collect_units(joined%text,joined%lo,joined%hi,joined%stmt,events(:ne),joined%units)
        call summarize(joined,file,ok,navigation=.true.)
    contains
        subroutine add_origin(name,idx,bytes)
            character(*), intent(in) :: name
            type(source_index), intent(in) :: idx
            integer, intent(in) :: bytes
            type(origin), allocatable :: more(:)
            integer :: k
            if (locations%count==size(locations%files)) then
                allocate(more(2*locations%count))
                do k=1,locations%count
                    call move_alloc(locations%files(k)%path,more(k)%path)
                    call move_alloc(locations%files(k)%ends,more(k)%ends)
                    more(k)%base=locations%files(k)%base
                end do
                call move_alloc(more,locations%files)
            end if
            locations%count=locations%count+1
            associate(f=>locations%files(locations%count))
                f%base=physical
                f%path=name
                k=idx%lexemes
                f%ends=pack(abs(idx%ends(:k)),iand(int(idx%kinds(:k)),inactive_bit-1)==newline)
            end associate
            physical=physical+bytes
        end subroutine

        recursive subroutine visit(name,v,id,base,depth)
            character(*), intent(in) :: name
            type(semantic_source), intent(in) :: v
            integer, intent(in) :: id,base,depth
            integer :: h,s,t,first
            if (depth>64) then
                write(error_unit,'(a)') name//': include nesting limit exceeded'
                ok=.false.
                return
            end if
            h=0
            if (id>=0) h=child(id)
            first=1
            do s=1,size(v%stmt)
                t=v%stmt(s)+1
                if (s<size(v%stmt)) then
                    if (t>v%stmt(s+1)) cycle
                end if
                do while(h/=0)
                    if (s<size(v%stmt)) then
                        if (source%history%includes(h)%local_offset>v%source_lo(t)) exit
                    end if
                    call append(v,first,s-1,base)
                    first=s
                    call cpp_include(h,depth+1)
                    if (.not.ok) return
                    h=sibling(h)
                end do
                if (s==size(v%stmt)) exit
                if (.not.include_line(v,s)) cycle
                call append(v,first,s-1,base)
                first=s+1
                call fortran_include(name,transfer(v%text(v%lo(t+1)+2:v%hi(t+1)-1), &
                    repeat(' ',v%hi(t+1)-v%lo(t+1)-2)),depth+1)
                if (.not.ok) return
            end do
            call append(v,first,size(v%stmt)-1,base)
        end subroutine

        recursive subroutine cpp_include(h,depth)
            integer, intent(in) :: h,depth
            type(source_index) :: idx
            integer :: base
            associate(a=>source%history%includes(h))
                if (.not.policy%owned(a%path)) return
                call joined%snapshot%add_integer(h)
                call index_buffer(a%path,a%text,idx,ok,.false.,.false.,a%mask,source%history,a%timeline,scratch)
                if (.not.ok) return
                base=physical
                call add_origin(a%path,idx,size(a%text))
                call visit(a%path,idx%view,h,base,depth)
            end associate
        end subroutine

        recursive subroutine fortran_include(parent,leaf,depth)
            character(*), intent(in) :: parent,leaf
            integer, intent(in) :: depth
            type(source_index) :: idx
            type(macro_table) :: empty
            character(:), allocatable :: name
            character, allocatable :: bytes(:)
            integer :: k,base
            logical :: exists
            do k=0,config%ndirs
                if (leaf(:1)=='/') then
                    name=leaf
                else if (k==0) then
                    name=parent(:index(parent,'/',back=.true.))//leaf
                else
                    name=config%dirs(k)%value//'/'//leaf
                end if
                inquire(file=name,exist=exists)
                if (.not.exists) cycle
                if (.not.policy%owned(name)) return
                !$omp critical(file_io)
                call read_source(name,bytes)
                !$omp end critical(file_io)
                ok=allocated(bytes)
                if (.not.ok) return
                ! Fortran INCLUDE is processed after CPP, without inheriting
                ! the surrounding macro environment.
                call index_buffer(name,bytes,idx,ok,config%standard,.false.,macros=empty)
                if (.not.ok) return
                call joined%snapshot%add_string(name)
                call joined%snapshot%add_bytes(bytes)
                base=physical
                call add_origin(name,idx,size(bytes))
                call visit(name,idx%view,-1,base,depth)
                return
            end do
        end subroutine

        subroutine append(v,first,last,base)
            type(semantic_source), intent(in) :: v
            integer, intent(in) :: first,last,base
            integer, allocatable :: more(:,:),lines(:)
            character, allocatable :: buffer(:)
            integer :: a,b,k,w,needed
            if (last<first) return
            a=v%stmt(first)+1
            b=v%stmt(last+1)
            if (nt+b-a+1>size(tokens,2)) then
                allocate(more(4,max(64,nt+b-a+1,2*size(tokens,2))))
                more(:,:nt)=tokens(:,:nt)
                call move_alloc(more,tokens)
            end if
            if (ns+last-first+1>size(starts)) then
                allocate(lines(max(16,ns+last-first+1,2*size(starts))))
                lines(:ns)=starts(:ns)
                call move_alloc(lines,starts)
            end if
            starts(ns+1:ns+last-first+1)=nt+v%stmt(first:last)-v%stmt(first)
            ns=ns+last-first+1
            needed=used+sum(v%hi(a:b)-v%lo(a:b))
            if (needed>size(text)) then
                allocate(buffer(max(256,needed,2*size(text))))
                buffer(:used)=text(:used)
                call move_alloc(buffer,text)
            end if
            do k=a,b
                w=v%hi(k)-v%lo(k)
                text(used+1:used+w)=v%text(v%lo(k)+1:v%hi(k))
                nt=nt+1
                tokens(:,nt)=[used,used+w,v%hash(k),base+v%source_lo(k)]
                used=used+w
            end do
        end subroutine
    end subroutine
end module
