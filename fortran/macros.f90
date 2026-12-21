! Inventory physical CPP directives, including branches a single build skips.
module macro_inventory
    use iso_fortran_env, only: int8, error_unit
    use bulk_scanner, only: scan_file, directive, code_token, signature
    use preprocessing, only: string, read_source, clean
    use conditions, only: identifier
    use project, only: names
    use tagging, only: quoted
    implicit none
    private
    public :: report_macros
    type counts
        integer :: tests=0, definitions=0, undefinitions=0
        integer :: before_set=0, written_in=0
    end type
contains
    subroutine report_macros(paths,query,json,status)
        type(string), intent(in) :: paths(:)
        character(*), intent(in) :: query
        logical, intent(in) :: json
        integer, intent(out) :: status
        type(names) :: keys
        type(counts), allocatable :: totals(:)
        integer :: f,i,includes
        logical :: ok
        includes=0
        status=2
        allocate(totals(16))
        do f=1,size(paths)
            call inventory(paths(f)%value,ok)
            if (.not.ok) return
        end do
        status=0
        if (len(query)>0) then
            if (.not.keys%has(query)) status=1
            return
        end if
        if (.not.json) then
            print '(i0,a,i0,a,i0,a)',count(totals%tests>0),' names tested; ',keys%n,' names total; ',includes,' includes'
            print '(i0,a)',count(totals%before_set>0),' names tested before an unconditional local #define or #undef'
            print '(a)','   Tests  Before set  Defines   Undefs  Name'
        end if
        do i=1,keys%n
            associate(c=>totals(i),name=>keys%list(i)%value)
                if (json) then
                    print '(a,i0,a,i0,a,i0,a,i0,a)', '{"name":'//quoted(name)//',"tests":',c%tests, &
                        ',"before_set":',c%before_set,',"defines":',c%definitions,',"undefs":',c%undefinitions,'}'
                else
                    print '(i8,i12,2i9,2x,a)', c%tests,c%before_set,c%definitions,c%undefinitions,name
                end if
            end associate
        end do
    contains
        subroutine inventory(path,success)
            character(*), intent(in) :: path
            logical, intent(out) :: success
            character, allocatable :: text(:)
            integer, allocatable :: ends(:)
            integer(int8), allocatable :: kinds(:)
            integer :: j,n,line,start,first,last,depth
            character(:), allocatable :: body
            logical :: leading
            success=.false.
            call read_source(path,text)
            if (.not.allocated(text)) return
            allocate(ends(2*size(text)+1),kinds(2*size(text)+1))
            n=scan_file(text,ends,.true.,kinds=kinds)
            if (n<0) then
                write(error_unit,'(a,i0)') path//': scanner error at byte ',-n
                return
            end if
            first=1
            line=1
            depth=0
            leading=.true.
            j=1
            do while(j<=n)
                last=abs(ends(j))
                if (first>last) then
                    j=j+1
                    cycle
                end if
                if (text(first)==achar(10).or.text(first)==achar(13)) then
                    line=line+1
                    leading=.true.
                else if (leading.and.text(first)=='#'.and.ends(j)>0.and.kinds(j)==code_token) then
                    start=line
                    body=transfer(text(first+1:last),repeat(' ',last-first))
                    do while(len(body)>0.and.j+2<=n)
                        if (body(len(body):)/=achar(92).or.kinds(j+2)/=directive) exit
                        j=j+2
                        line=line+1
                        first=abs(ends(j-1))+1
                        last=abs(ends(j))
                        body=body(:len(body)-1)//transfer(text(first:last),repeat(' ',last-first+1))
                    end do
                    call clean(body,success)
                    if (.not.success) then
                        write(error_unit,'(a,i0,a)') path//':',start,': invalid preprocessor comment'
                        return
                    end if
                    call record(adjustl(body),start,depth)
                    leading=.false.
                else if (kinds(j)/=signature.and.text(first)/=' '.and.text(first)/=achar(9)) then
                    leading=.false.
                end if
                first=last+1
                j=j+1
            end do
            success=.true.
        end subroutine

        subroutine record(body,line,depth)
            character(*), intent(in) :: body
            integer, intent(in) :: line
            integer, intent(inout) :: depth
            character(:), allocatable :: op,name
            character :: ch
            type(counts), allocatable :: more(:)
            integer :: p,n,slot
            logical :: expression
            n=identifier(body)
            op=body(:n)
            select case(op)
            case ('if','ifdef','ifndef')
                depth=depth+1
            case ('endif')
                depth=max(0,depth-1)
            end select
            expression=.false.
            select case(op)
            case ('include')
                includes=includes+1
                return
            case ('if','elif')
                expression=.true.
            case ('ifdef','ifndef','elifdef','elifndef','define','undef')
            case default
                return
            end select
            p=n+1
            do while(p<=len(body))
                ch=body(p:p)
                if (ch=="'".or.ch=='"') then
                    p=p+1
                    do while(p<=len(body))
                        if (body(p:p)==ch) exit
                        if (body(p:p)==achar(92)) p=p+1
                        p=p+1
                    end do
                    p=p+1
                    cycle
                end if
                n=identifier(body(p:))
                if (n==0) then
                    p=p+1
                    ! Do not count hexadecimal digits or integer suffixes.
                    if (index('0123456789',ch)>0) p=p+identifier(body(p:))
                    cycle
                end if
                name=body(p:p+n-1)
                p=p+n
                if (expression.and.name=='defined') cycle
                call keys%add(name,slot)
                if (slot>size(totals)) then
                    allocate(more(2*size(totals)))
                    more(:size(totals))=totals
                    call move_alloc(more,totals)
                end if
                associate(c=>totals(slot))
                    select case(op)
                    case ('define')
                        c%definitions=c%definitions+1
                        if (depth==0) c%written_in=f
                    case ('undef')
                        c%undefinitions=c%undefinitions+1
                        if (depth==0) c%written_in=f
                    case default
                        c%tests=c%tests+1
                        if (c%written_in/=f) c%before_set=c%before_set+1
                    end select
                end associate
                if (query==name) then
                    if (json) then
                        print '(a,i0,a)', '{"name":'//quoted(name)//',"path":'//quoted(paths(f)%value)// &
                            ',"line":',line,',"directive":'//quoted(op)//'}'
                    else
                        print '(a,i0,a)', paths(f)%value//':',line,': #'//trim(body)
                    end if
                end if
                if (.not.expression) return
            end do
        end subroutine
    end subroutine
end module
