! Inventory physical CPP directives, including branches a single build skips.
module flint_macros
    use iso_fortran_env, only: int8, error_unit
    use bulk_scanner, only: scan_file, directive, code_token, signature
    use preprocessing, only: string, read_source, clean
    use conditions, only: identifier
    use project_names, only: names
    implicit none
    private
    public :: macro_index, string, macro_visitor
    type, abstract :: macro_visitor
    contains
        procedure(macro_event), deferred :: accept
    end type
    abstract interface
        subroutine macro_event(self,name,path,line,op,body)
            import macro_visitor
            class(macro_visitor), intent(inout) :: self
            character(*), intent(in) :: name,path,op,body
            integer, intent(in) :: line
        end subroutine
    end interface
    type counts
        integer :: tests=0, definitions=0, undefinitions=0
        integer :: before_set=0, written_in=0
    end type
    type macro_index
        type(names) :: keys
        type(counts), allocatable :: totals(:)
        integer :: includes=0
    contains
        procedure :: build
    end type
contains
    subroutine build(self,paths,ok,visit)
        class(macro_index), intent(out) :: self
        type(string), intent(in) :: paths(:)
        logical, intent(out) :: ok
        class(macro_visitor), optional, intent(inout) :: visit
        integer :: f
        ok=.true.
        allocate(self%totals(16))
        do f=1,size(paths)
            call inventory(paths(f)%value,ok)
            if (.not.ok) return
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
                self%includes=self%includes+1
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
                call self%keys%add(name,slot)
                if (slot>size(self%totals)) then
                    allocate(more(2*size(self%totals)))
                    more(:size(self%totals))=self%totals
                    call move_alloc(more,self%totals)
                end if
                associate(c=>self%totals(slot))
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
                if (present(visit)) call visit%accept(name,paths(f)%value,line,op,body)
                if (.not.expression) return
            end do
        end subroutine
    end subroutine
end module
