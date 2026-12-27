! Semantic analysis needs the statement order of a compilation unit, even
! when a procedure starts in one file and its executable part is in another.
! No joined offset is an edit location.
module inclusion
    use iso_fortran_env, only: error_unit
    use bulk_scanner, only: matches_key, outline, inactive_bit, newline
    use syntax, only: collect_units
    use preprocessing, only: options, macro_table, read_source
    use source_selection, only: select_source
    use expansion, only: semantic_source, expansion_workspace
    use frontend, only: source_file, source_index, index_buffer
    use project, only: project_file, summarize
    use project_names, only: names
    implicit none
    private
    public :: source_locations, summarize_includes, include_policy, all_headers
    public :: compose_includes, primary_map

    ! Whole statements are copied verbatim in token order. Each run has
    ! a constant statement shift and a (possibly different) token shift.
    type primary_run
        integer :: first,last,statement_shift,begin_token,end_token,token_shift
    end type
    type primary_map
        private
        type(primary_run), allocatable :: runs(:)
        integer :: count=0
    contains
        procedure :: translate
        procedure :: original_token
    end type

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

    type, extends(include_policy) :: all_headers
    contains
        procedure :: owned => include_all
    end type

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
    logical function include_all(self,name)
        class(all_headers), intent(in) :: self
        character(*), intent(in) :: name
        include_all=.true.
    end function

    subroutine translate(self,s,joined_statement,shift)
        class(primary_map), intent(in) :: self
        integer, intent(in) :: s
        integer, intent(out) :: joined_statement,shift
        integer :: lo,hi,k
        joined_statement=0
        shift=0
        lo=1
        hi=self%count
        do while(lo<=hi)
            k=(lo+hi)/2
            associate(r=>self%runs(k))
                if (s<r%first) then
                    hi=k-1
                else if (s>r%last) then
                    lo=k+1
                else
                    joined_statement=s+r%statement_shift
                    shift=r%token_shift
                    return
                end if
            end associate
        end do
    end subroutine

    ! A name introduced in an include has no primary-file token ID.
    integer function original_token(self,t) result(original)
        class(primary_map), intent(in) :: self
        integer, intent(in) :: t
        integer :: lo,hi,k
        original=0
        lo=1
        hi=self%count
        do while(lo<=hi)
            k=(lo+hi)/2
            associate(r=>self%runs(k))
                if (t<r%begin_token) then
                    hi=k-1
                else if (t>r%end_token) then
                    lo=k+1
                else
                    original=t-r%token_shift
                    return
                end if
            end associate
        end do
    end function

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
        call compose_includes(path,source,config,policy,joined,ok,locations)
        if (.not.ok) return
        if (allocated(joined%stmt)) then
            call summarize(joined,file,ok,navigation=.true.)
        else
            call summarize(source%index%view,file,ok,history=source%history,navigation=.true.)
        end if
    end subroutine

    ! Leave joined unallocated when the primary view alone suffices.
    subroutine compose_includes(path,source,config,policy,joined,ok,locations,mapping,headers)
        character(*), intent(in) :: path
        type(source_file), intent(in) :: source
        type(options), intent(in) :: config
        class(include_policy), intent(in) :: policy
        type(semantic_source), intent(out) :: joined
        logical, intent(out) :: ok
        type(source_locations), optional, intent(out) :: locations
        type(primary_map), optional, intent(out) :: mapping
        ! Build prerequisites include files even when they contribute no statements.
        type(names), optional, intent(out) :: headers
        type(expansion_workspace) :: scratch
        integer, allocatable :: child(:),sibling(:),events(:),tokens(:,:),starts(:)
        character, allocatable :: text(:)
        integer :: i,j,n,nt,ns,used,physical,ne
        logical :: compose

        n=source%history%included
        ok=.true.
        if (present(locations)) allocate(locations%files(max(4,n+1)))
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
        if (.not.compose) return
        if (present(mapping)) allocate(mapping%runs(4))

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
    contains
        subroutine add_origin(name,idx,bytes)
            character(*), intent(in) :: name
            type(source_index), intent(in) :: idx
            integer, intent(in) :: bytes
            type(origin), allocatable :: more(:)
            integer :: k
            if (present(headers).and.name/=path) call headers%add(name)
            if (.not.present(locations)) then
                physical=physical+bytes
                return
            end if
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
                    call append(v,first,s-1,base,id)
                    first=s
                    call cpp_include(h,depth+1)
                    if (.not.ok) return
                    h=sibling(h)
                end do
                if (s==size(v%stmt)) exit
                if (.not.include_line(v,s)) cycle
                call append(v,first,s-1,base,id)
                first=s+1
                call fortran_include(name,transfer(v%text(v%lo(t+1)+2:v%hi(t+1)-1), &
                    repeat(' ',v%hi(t+1)-v%lo(t+1)-2)),depth+1)
                if (.not.ok) return
            end do
            call append(v,first,size(v%stmt)-1,base,id)
        end subroutine

        recursive subroutine cpp_include(h,depth)
            integer, intent(in) :: h,depth
            type(source_index) :: idx
            integer :: base
            associate(a=>source%history%includes(h))
                if (.not.policy%owned(a%path)) return
                call joined%snapshot%add_integer(h)
                call index_buffer(a%path,a%text,idx,ok,source%index%fixed.and.config%standard,.false., &
                                  a%mask,source%history,a%timeline,scratch, &
                                  source%index%fixed,config%fixed_length,a%selected)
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
            character, allocatable :: bytes(:),selected(:)
            integer :: k,base
            logical :: exists
            do k=0,config%ndirs+1
                if (leaf(:1)=='/') then
                    if (k>0) exit
                    name=leaf
                else if (k==0) then
                    name=parent(:index(parent,'/',back=.true.))//leaf
                else if (k<=config%ndirs) then
                    name=config%dirs(k)%value//'/'//leaf
                else
                    if (.not.associated(config%search)) exit
                    call config%search%resolve(leaf,name,ok)
                    if (.not.ok) then
                        write(error_unit,'(a)') parent//': cannot resolve include '//leaf
                        return
                    end if
                    if (.not.allocated(name)) exit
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
                call select_source(name,bytes,.false.,config%openmp,source%index%fixed,selected,ok)
                if (.not.ok) return
                call index_buffer(name,bytes,idx,ok,config%standard,.false.,macros=empty, &
                                  fixed=source%index%fixed,fixed_length=config%fixed_length,selected=selected)
                if (.not.ok) return
                call joined%snapshot%add_string(name)
                call joined%snapshot%add_bytes(bytes)
                base=physical
                call add_origin(name,idx,size(bytes))
                call visit(name,idx%view,-1,base,depth)
                return
            end do
            if (present(headers)) then
                write(error_unit,'(a)') parent//': missing include '//leaf
                ok=.false.
            end if
        end subroutine

        subroutine append(v,first,last,base,id)
            type(semantic_source), intent(in) :: v
            integer, intent(in) :: first,last,base,id
            type(primary_run), allocatable :: runs(:)
            integer, allocatable :: more(:,:),lines(:)
            character, allocatable :: buffer(:)
            integer :: a,b,k,w,needed
            if (last<first) return
            a=v%stmt(first)+1
            b=v%stmt(last+1)
            if (id==0.and.present(mapping)) then
                if (mapping%count==size(mapping%runs)) then
                    allocate(runs(2*mapping%count))
                    runs(:mapping%count)=mapping%runs
                    call move_alloc(runs,mapping%runs)
                end if
                mapping%count=mapping%count+1
                mapping%runs(mapping%count)=primary_run(first,last,ns+1-first,nt+1,nt+b-a+1,nt+1-a)
            end if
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
