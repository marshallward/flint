! reStructuredText backend. The model is immutable after extraction;
! page identities and cross-references belong to this project-wide pass.
module rst
    use iso_c_binding, only: c_int,c_char,c_null_char
    use iso_fortran_env, only: error_unit
    use documentation
    use project, only: project_unit, collect_project, child, published, resolve
    use graphs, only: graph_options, graph_node, connect, export_graphs
    use paths, only: lower, open_output
    implicit none
    private
    public :: generate, doc_options
    type doc_options
        character(:), allocatable :: title,index_file,reports
    end type
    character(*), parameter :: lf=achar(10), slash=achar(92)
    type, extends(project_unit) :: entry
        integer :: page=0,section=0
        character(:), allocatable :: qualified,id
        type(names) :: calls,callers,specifics,external
    end type
    interface
        integer(c_int) function ensure_directory(path) bind(c)
            import c_int,c_char
            character(c_char), intent(in) :: path(*)
        end function
    end interface
contains
    function anchor(name) result(out)
        character(*), intent(in) :: name
        character(:), allocatable :: out
        character(6) :: hex
        integer :: j
        out='flint-'
        j=1
        do while(j<=len(name))
            select case(name(j:j))
            case ('a':'z','0':'9')
                out=out//name(j:j)
            case ('_')
                out=out//'-0'
            case (':')
                out=out//'-1'
                j=j+1
            case default
                write(hex,'(z6.6)') iachar(name(j:j))
                out=out//'-2'//lower(hex)
            end select
            j=j+1
        end do
    end function

    function plain(text,indent,indent_blank) result(out)
        character(*), intent(in) :: text,indent
        logical, optional, intent(in) :: indent_blank
        character(:), allocatable :: out,buf
        integer :: j,n,breaks,k
        logical :: space,start,enumeration,blank
        character :: c
        blank=.false.
        if (present(indent_blank)) blank=indent_blank
        allocate(character(2*len(text)+len(indent)*count_breaks(text)+2) :: buf)
        n=0
        space=.false.
        breaks=0
        do j=1,len(text)
            c=text(j:j)
            if (iachar(c)<=32) then
                space=n>0
                if (c==lf) breaks=breaks+1
                cycle
            end if
            start=n==0.or.breaks>1
            if (space) then
                if (breaks>1) then
                    n=n+1
                    buf(n:n)=lf
                    if (blank) then
                        buf(n+1:n+len(indent))=indent
                        n=n+len(indent)
                    end if
                    buf(n+1:n+1+len(indent))=lf//indent
                    n=n+1+len(indent)
                else
                    n=n+1
                    buf(n:n)=' '
                end if
            end if
            space=.false.
            breaks=0
            enumeration=.false.
            if (start) then
                k=verify(text(j:),'abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ')
                if (k==1) k=verify(text(j:),'0123456789')
                if (k>1) then
                    k=j+k-1
                    enumeration=index('.)',text(k:k))>0
                    if (k<len(text)) enumeration=enumeration.and.iachar(text(k+1:k+1))<=32
                end if
            end if
            if (enumeration.or.index(slash//'`*_|[]:<>',c)>0.or.(start.and.index('!"#$%&''()+,-./;=?@^{}~',c)>0)) then
                n=n+1
                buf(n:n)=slash
            end if
            n=n+1
            buf(n:n)=c
        end do
        out=buf(:n)
    end function

    integer function count_breaks(text)
        character(*), intent(in) :: text
        integer :: i
        count_breaks=0
        do i=1,len(text)
            if (text(i:i)==lf) count_breaks=count_breaks+1
        end do
    end function

    include 'markup.inc'

    subroutine generate(docs,dir,markup,graph,options,ok)
        type(doc_options), intent(in) :: options
        type(graph_options), intent(in) :: graph
        type(graph_node), allocatable :: nodes(:)
        type(document), target, intent(in) :: docs(:)
        character(*), intent(in) :: dir,markup
        logical, intent(out) :: ok
        type(entry), allocatable :: entries(:)
        type(unit_doc), target :: external
        type(names) :: ordered
        logical, allocatable :: visiting(:)
        integer :: f,i,j,k,n,page,out,status,section,target
        character(:), allocatable :: title,file,label,origin,remote,key
        character(40), parameter :: headings(4)=[character(40) :: 'Data Types','Generic Interfaces', &
            'Procedure Interfaces','Functions/Subroutines']
        character(40), parameter :: details(4)=[character(40) :: 'Type Documentation', &
            'Generic Interface Documentation','Procedure Interface Documentation','Functions/Subroutine Documentation']
        logical :: found,data,ambiguous
        integer :: unresolved,external_log
        character(:), allocatable :: scope_key,message
        ok=.false.
        n=1
        do f=1,size(docs)
            n=n+ubound(docs(f)%units,1)
        end do
        allocate(entries(n),visiting(n))
        visiting=.false.
        call collect_project(docs,external,entries,ok)
        if (.not.ok) return
        ok=.false.
        do i=1,n
            associate(e=>entries(i),d=>entries(i)%unit)
                e%page=e%root
                if (e%page==0) cycle
                if (e%page==i) then
                    e%qualified=d%name
                    cycle
                end if
                e%section=merge(3,4,d%body)
                if (d%kind=='type') e%section=1
                if (d%kind=='interface') e%section=2
                e%qualified=entries(e%parent)%qualified//'::'
                if (e%section==2) e%qualified=e%qualified//'interface::'
                e%qualified=e%qualified//d%name
                e%id=anchor(lower(e%qualified))
            end associate
        end do
        if (allocated(options%index_file)) then
            key=lower(options%index_file(:len(options%index_file)-4))
            do i=1,n
                if (entries(i)%page/=i) cycle
                if (key/=lower(entries(i)%key)) cycle
                write(error_unit,'(a)') 'Index filename conflicts with a module page: '//options%index_file
                return
            end do
        end if
        if (allocated(options%reports)) then
            call open_output(options%reports,'unresolved.txt',unresolved)
            call open_output(options%reports,'external.txt',external_log)
        end if
        if (graph%format/=''.and.graph%depth>0) then
            allocate(nodes(n))
            do i=2,n
                if (entries(i)%section<2) cycle
                associate(e=>entries(i),v=>nodes(i))
                    v%key=lower(e%qualified)
                    v%id=e%id
                    v%page=entries(e%page)%key
                    if (e%page==1) v%key(:len(v%page))=v%page
                    v%module_name=entries(e%page)%unit%name
                    v%label=e%unit%name
                    if (e%parent/=e%page) then
                        key=lower(entries(e%parent)%qualified)
                        v%label=key(len(v%page)+3:)//achar(92)//'n'//v%label
                    end if
                    if (e%section==2) v%label=v%label//' (interface)'
                    if (.not.published(entries,i)) v%label=v%label//' [private/internal]'
                    v%root=e%unit%kind/='program'.and.(published(entries,i).or.graph%include_private)
                end associate
            end do
        end if
        do i=2,n
            if (entries(i)%section==0) cycle
            associate(e=>entries(i),d=>entries(i)%unit)
                do j=1,d%specifics%n
                    key=d%specifics%list(j)%value
                    target=child(entries,e%parent,key,.true.)
                    if (target==0) cycle
                    if (published(entries,target)) call e%specifics%add(link(i,target,entries(target)%unit%name))
                end do
                ordered=d%calls
                call sort_names(ordered)
                scope_key=lower(e%qualified)
                if (e%page==1) scope_key(:8)='External'
                do j=1,ordered%n
                    label=ordered%list(j)%value
                    key=lower(label)
                    target=resolve(entries,visiting,i,key,origin,remote,data,ambiguous)
                    if (target==0) then
                        if (data) cycle
                        if (len(origin)>0) then
                            call e%external%add(origin//' '//label//' '//remote)
                            if (allocated(options%reports)) write(external_log,'(a)') &
                                scope_key//': '//label//': : '//origin//'::'//remote
                        else
                            message=scope_key//': '//label//': '
                            if (ambiguous) then
                                message=message//'ambiguous reference'
                            else
                                message=message//'unresolved reference'
                            end if
                            if (allocated(options%reports)) write(unresolved,'(a)') message
                            write(error_unit,'(a)') 'docs generate: '//message
                        end if
                        cycle
                    end if
                    if (key==entries(target)%key) label=entries(target)%unit%name
                    if (allocated(nodes)) call connect(nodes,i,target)
                    if (published(entries,target)) call e%calls%add(link(i,target,label))
                    call entries(target)%callers%add(lower(e%qualified)//' '//link(target,i,e%qualified))
                end do
            end associate
        end do
        if (allocated(options%reports)) then
            close(external_log)
            close(unresolved)
        end if
        if (ensure_directory(dir//c_null_char)/=0) return
        if (allocated(nodes)) then
            call export_graphs(nodes,dir,graph,ok)
            if (.not.ok) return
            ok=.false.
        end if
        do page=1,n
            if (entries(page)%page/=page) cycle
            file=dir//'/'//entries(page)%key//'.rst'
            open(newunit=out,file=file,status='replace',action='write',iostat=status)
            if (status/=0) then
                write(error_unit,'(a)') 'Cannot write '//file
                return
            end if
            associate(d=>entries(page)%unit)
                title=d%name//' module reference'
                if (d%kind=='submodule') title=d%name//' submodule reference'
                call emit(repeat('=',len(title))//lf//title//lf//repeat('=',len(title))//lf//prose(d%summary,'')//lf)
                do section=1,4
                    found=.false.
                    do k=2,n
                        if (entries(k)%parent/=page.or.entries(k)%section/=section) cycle
                        if (.not.found) then
                            title=trim(headings(section))
                            call emit(title//lf//repeat('=',len(title))//lf//'.. list-table::'//lf)
                            found=.true.
                        end if
                        call emit('   * - '//link(page,k,entries(k)%unit%name)//lf//'     - '// &
                            prose(entries(k)%unit%summary,'       ',overview=.true.)//lf//lf)
                    end do
                end do
                if (len(d%footer)>0) call emit('Detailed Description'//lf//repeat('=',20)//lf//prose(d%footer,'')//lf)
                do section=1,4
                    found=.false.
                    do k=2,n
                        if (entries(k)%parent/=page.or.entries(k)%section/=section) cycle
                        if (.not.found) then
                            title=trim(details(section))
                            call emit(title//lf//repeat('=',len(title)))
                            if (section/=1) call emit('')
                            found=.true.
                        end if
                        call render(k,'')
                    end do
                end do
            end associate
            close(out,iostat=status)
            if (status/=0) return
        end do
        if (allocated(options%index_file)) call write_index()
        ok=.true.
    contains
        subroutine write_index()
            integer :: pages(n),h,m,num,length
            character(:), allocatable :: suffix
            file=dir//'/'//options%index_file
            call open_output(dir,options%index_file,out)
            title='API reference'
            if (allocated(options%title)) title=options%title
            length=0
            do h=1,len(title)
                if (iand(iachar(title(h:h)),192)/=128) length=length+1
            end do
            call emit(title//lf//repeat('=',length)//lf//lf//'Modules'//lf//'-------'//lf)
            suffix='.rst'
            if (graph%html) suffix='.html'
            num=0
            do h=1,n
                if (entries(h)%page/=h) cycle
                do m=num,1,-1
                    if (lower(entries(pages(m))%key)<lower(entries(h)%key)) exit
                    pages(m+1)=pages(m)
                end do
                pages(m+1)=h
                num=num+1
            end do
            do h=1,num
                associate(e=>entries(pages(h)))
                    call emit('* `'//e%unit%name//' <'//e%key//suffix//'>`__')
                end associate
            end do
            close(out)
        end subroutine

        function prose(text,pad,overview) result(value)
            character(*), intent(in) :: text,pad
            logical, optional, intent(in) :: overview
            character(:), allocatable :: value
            integer :: split
            if (markup=='plain') then
                value=plain(text,pad,present(overview))
                if (.not.present(overview).and.len(value)>0) value=pad//value
                return
            end if
            if (markup=='rst') then
                value=dedent(text)
            else
                value=doxygen(text,file)
            end if
            if (present(overview)) then
                split=index(value,lf//lf)
                if (split>0) value=value(:split-1)
                if (index(adjustl(value),'.. ')==1) value=''
                value=replace_all(value,lf,lf//pad)
            else
                value=indented(value,pad)
            end if
        end function

        subroutine emit(line)
            character(*), intent(in) :: line
            write(out,'(a)',iostat=status) line
            if (status/=0) then
                write(error_unit,'(a)') 'Cannot write '//file
                stop 2,quiet=.true.
            end if
        end subroutine

        function link(current,dest,text) result(value)
            integer, intent(in) :: current,dest
            character(*), intent(in) :: text
            character(:), allocatable :: value
            character(:), allocatable :: url
            if (graph%html) then
                url='#'//entries(dest)%id
                if (entries(current)%page/=entries(dest)%page) url=entries(entries(dest)%page)%key//'.html'//url
                value='`'//plain(text,'')//' <'//url//'>`__'
            else if (entries(current)%page==entries(dest)%page) then
                value='`'//plain(text,'')//' <'//entries(dest)%id//'_>`__'
            else
                value='``'//text//'``'
            end if
        end function

        recursive subroutine render(idx,indent)
            integer, intent(in) :: idx
            character(*), intent(in) :: indent
            character(:), allocatable :: pad,body,line,heading,library,item,modname
            integer :: h,m,b,c
            logical :: container,params
            associate(e=>entries(idx),d=>entries(idx)%unit)
                container=e%section/=1.and.d%kind/='program'
                pad=indent
                if (container) then
                    call emit(indent//'.. container:: api-procedure'//lf)
                    pad=pad//'   '
                end if
                body=pad//'.. _'//e%id//':'//lf//lf//pad//d%signature//lf
                line=prose(d%summary,pad//'  ')
                body=body//line
                body=body//lf//lf
                params=.false.
                do h=1,d%count
                    associate(v=>d%vars(h))
                        if (len(v%description)==0) cycle
                        if (.not.params) body=body//pad//'  Parameters'//lf
                        params=.true.
                        line=pad//'    - **'//v%name//'**'
                        if (markup=='plain') then
                            line=line//' :: '
                            if (len(v%intent)>0) line=line//'['//v%intent//'] '
                            body=body//line//plain(v%description,pad//'      ',.true.)//lf//lf
                        else
                            if (len(v%intent)>0) line=line//' ['//v%intent//']'
                            body=body//line//lf//lf//prose(v%description,pad//'      ')//lf//lf
                        end if
                    end associate
                end do
                heading='Implementations'
                do h=idx+1,n
                    if (entries(h)%parent/=e%parent.or.entries(h)%section/=3) cycle
                    if (d%specifics%has(entries(h)%key)) heading='Specific Procedures'
                end do
                call links(body,pad,heading,e%specifics)
                call links(body,pad,'Calls into',e%calls)
                call sort_names(e%callers)
                call links(body,pad,'Called by',e%callers)
                if (e%external%n>0) then
                    call sort_names(e%external)
                    body=body//lf//pad//'.. container:: external-calls'//lf//lf//pad//'   .. rubric:: External calls'//lf
                    library=''
                    do h=1,e%external%n
                        item=e%external%list(h)%value
                        b=index(item,' ')
                        c=index(item,' ',back=.true.)
                        modname=item(:b-1)
                        if (modname/=library) then
                            library=modname
                            body=body//lf//pad//'   '//plain(library,'')//lf
                        end if
                        body=body//pad//'     * ``'//item(b+1:c-1)//'`` (``'//library//'::'//item(c+1:)//'``)'//lf
                    end do
                    body=body//lf
                end if
                m=len(body)-1
                if (container) then
                    m=verify(body,' '//lf,back=.true.)
                    m=m+1
                end if
                call emit(body(:m))
                do h=idx+1,n
                    if (entries(h)%parent==idx.and.entries(h)%section>0) call render(h,pad//'  ')
                end do
            end associate
        end subroutine
    end subroutine

    subroutine links(body,pad,title,items)
        character(:), allocatable, intent(inout) :: body
        character(*), intent(in) :: pad,title
        type(names), intent(in) :: items
        integer :: i,start
        if (items%n==0) return
        body=body//lf//pad//title//lf
        do i=1,items%n
            start=1
            if (title=='Called by') start=index(items%list(i)%value,' ')+1
            body=body//pad//'  '//items%list(i)%value(start:)//lf
        end do
        body=body//lf
    end subroutine

    subroutine sort_names(items)
        type(names), intent(inout) :: items
        integer :: i,j
        character(:), allocatable :: tmp
        do i=2,items%n
            call move_alloc(items%list(i)%value,tmp)
            j=i
            do while(j>1)
                if (items%list(j-1)%value<=tmp) exit
                call move_alloc(items%list(j-1)%value,items%list(j)%value)
                j=j-1
            end do
            call move_alloc(tmp,items%list(j)%value)
        end do
    end subroutine
end module
