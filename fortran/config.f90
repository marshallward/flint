! The formatter schema uses TOML tables, booleans, positive widths and
! arrays of strings. Reject unsupported syntax before applying any edits.
module format_config
    use iso_fortran_env, only: error_unit
    use preprocessing, only: read_source, string
    use paths, only: canonical, lower, files, nfiles
    use formatting
    implicit none
    private
    public :: configure, exclusions
    type exclusions
        type(string), allocatable :: paths(:)
    contains
        procedure :: add
    end type
contains
    subroutine add(self,path)
        class(exclusions), intent(inout) :: self
        character(*), intent(in) :: path
        character(:), allocatable :: full
        full=canonical(path)
        if (.not.allocated(self%paths)) allocate(self%paths(0))
        if (len(full)>0) self%paths=[self%paths,string(full)]
    end subroutine

    subroutine filter(omit)
        type(exclusions), intent(in) :: omit
        character(:), allocatable :: path
        integer :: i,j,k
        if (.not.allocated(omit%paths)) return
        k=0
        sources: do i=1,nfiles
            path=canonical(files(i)%value)
            do j=1,size(omit%paths)
                associate(prefix=>omit%paths(j)%value)
                    if (prefix=='/'.or.index(path//'/',prefix//'/')==1) cycle sources
                end associate
            end do
            k=k+1
            if (i/=k) call move_alloc(files(i)%value,files(k)%value)
        end do sources
        nfiles=k
    end subroutine

    subroutine configure(opts,explicit,cli)
        type(policy), intent(inout) :: opts
        character(:), allocatable, intent(in) :: explicit
        type(exclusions), intent(in) :: cli
        type(exclusions) :: omit
        character(:), allocatable :: dir,path
        character, allocatable :: bytes(:)
        logical :: exists
        if (allocated(explicit)) then
            path=canonical(explicit)
            if (len(path)==0) then
                write(error_unit,'(a)') 'Cannot open configuration: '//explicit
                stop 2,quiet=.true.
            end if
        else
            dir=canonical('.')
            do while(len(dir)>0)
                inquire(file=dir//'/flint.toml',exist=exists)
                if (exists) then
                    path=canonical(dir//'/flint.toml')
                    exit
                end if
                if (dir=='/') exit
                dir=dir(:max(1,index(dir,'/',back=.true.)-1))
            end do
        end if
        if (allocated(path)) then
            call read_source(path,bytes)
            if (.not.allocated(bytes)) stop 2,quiet=.true.
            call parse(path,transfer(bytes,repeat(' ',size(bytes)))//achar(10),opts,omit)
        end if
        if (any(opts%only)) opts%enabled=opts%only
        opts%enabled=opts%enabled.and..not.opts%skip
        if (opts%continuation==0) opts%continuation=2*opts%width
        if (opts%declaration==0) opts%declaration=opts%width
        if (allocated(cli%paths)) then
            call filter(cli)
        else
            call filter(omit)
        end if
    end subroutine

    subroutine parse(path,src,opts,omit)
        character(*), intent(in) :: path,src
        type(policy), intent(inout) :: opts
        type(exclusions), intent(inout) :: omit
        character(*), parameter :: lf=achar(10),ws=' '//achar(9)//achar(13)
        character(:), allocatable :: table,key,name,value,seen,excluded,dir
        integer :: p,n,line,i,r,num,status
        logical :: header,flag
        n=len(src)
        p=1
        line=1
        table=''
        seen=lf
        dir=path(:index(path,'/',back=.true.))
        do
            call spaces(.true.)
            if (p>n) exit
            header=src(p:p)=='['
            if (header) p=p+1
            key=''
            do
                call spaces(.false.)
                i=p
                do while(p<=n)
                    if (index('abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789_-',src(p:p))==0) exit
                    p=p+1
                end do
                if (p==i) call fail('expected a key')
                key=key//src(i:p-1)
                call spaces(.false.)
                if (src(p:p)/='.') exit
                key=key//'.'
                p=p+1
            end do
            if (.not.header.and.len(table)>0) key=table//'.'//key
            if (index(seen,lf//key//lf)>0) call fail('duplicate key: '//key)
            seen=seen//key//lf
            if (header) then
                call expect(']')
                if (key/='format'.and..not.any('format.'//rules==key)) call fail('unknown table: '//key)
                table=key
            else
                call expect('=')
                call spaces(.false.)
                if (index(key,'format.')/=1) call fail('expected format table')
                name=key(8:)
                r=0
                i=index(name,'.')
                if (i>0) then
                    r=findloc(rules,name(:i-1),dim=1)
                    if (r==0) call fail('unknown rule: '//name(:i-1))
                    name=name(i+1:)
                end if
                select case(name)
                case ('rules','exclude','excluded-functions')
                    if (r/=merge(commas,0,name=='excluded-functions')) call fail('invalid option: '//key)
                    call list()
                case ('strict','do-controls','module-contents')
                    if (name=='strict'.and.(r<assignment.or.r>indentation)) call fail('invalid option: '//key)
                    if (name=='do-controls'.and.r/=assignment) call fail('invalid option: '//key)
                    if (name=='module-contents'.and.r/=indentation) call fail('invalid option: '//key)
                    flag=index(src(p:),'true')==1
                    if (.not.flag.and.index(src(p:),'false')/=1) call fail('expected boolean: '//key)
                    p=p+merge(4,5,flag)
                    if (name=='strict'.and..not.opts%strict_set) opts%strict(r)=flag
                    if (name=='do-controls'.and..not.opts%controls_set) opts%controls=flag
                    if (name=='module-contents') opts%module_contents=flag
                case ('width','continuation-width','declaration-continuation-width')
                    if (r/=indentation) call fail('invalid option: '//key)
                    i=p
                    do while(index('0123456789',src(p:p))>0)
                        p=p+1
                    end do
                    if (i==p.or.src(i:i)=='0') call fail('expected positive integer: '//key)
                    read(src(i:p-1),*,iostat=status) num
                    if (status/=0) call fail('invalid width: '//key)
                    if (num>shiftr(huge(num),1)) call fail('width too large: '//key)
                    if (name=='width') opts%width=num
                    if (name=='continuation-width') opts%continuation=num
                    if (name=='declaration-continuation-width') opts%declaration=num
                case default
                    call fail('unknown option: '//key)
                end select
            end if
            call spaces(.false.)
            if (src(p:p)/=lf) call fail('unexpected text after '//key)
        end do
    contains
        subroutine fail(message)
            character(*), intent(in) :: message
            write(error_unit,'(a,i0,a)') path//':',line,': '//message
            stop 2,quiet=.true.
        end subroutine
        subroutine expect(c)
            character, intent(in) :: c
            if (p>n) call fail('unexpected end of file')
            if (src(p:p)/=c) call fail('expected '//c)
            p=p+1
        end subroutine
        subroutine spaces(multiline)
            logical, intent(in) :: multiline
            do while(p<=n)
                if (src(p:p)=='#') p=p+index(src(p:),lf)-1
                if (src(p:p)==lf.and.multiline) then
                    line=line+1
                else if (index(ws,src(p:p))==0) then
                    exit
                end if
                p=p+1
            end do
        end subroutine
        subroutine list()
            character :: quote,c
            call expect('[')
            if (name=='rules') opts%enabled=.false.
            excluded=','
            do
                call spaces(.true.)
                if (p>n) call fail('unterminated list')
                if (src(p:p)==']') exit
                quote=src(p:p)
                if (quote/='"'.and.quote/="'") call fail('expected string in '//key)
                p=p+1
                value=''
                do while(src(p:p)/=quote)
                    c=src(p:p)
                    if (c==lf.or.c==achar(0)) call fail('invalid string')
                    if (quote=='"'.and.c==achar(92)) then
                        p=p+1
                        c=src(p:p)
                        select case(c)
                        case ('"',achar(92))
                        case ('t')
                            c=achar(9)
                        case default
                            call fail('unsupported string escape')
                        end select
                    end if
                    value=value//c
                    p=p+1
                end do
                if (len(value)==0) call fail('empty string in '//key)
                p=p+1
                select case(name)
                case ('rules')
                    if (len_trim(value)/=len(value).or..not.any(rules==value)) call fail('unknown rule: '//value)
                    opts%enabled=opts%enabled.or.rules==value
                case ('exclude')
                    if (value(1:1)/='/') value=dir//value
                    call omit%add(value)
                case ('excluded-functions')
                    excluded=excluded//lower(value)//','
                end select
                call spaces(.true.)
                if (p>n) call fail('unterminated list')
                if (src(p:p)==']') exit
                call expect(',')
            end do
            p=p+1
            if (name=='excluded-functions'.and..not.allocated(opts%excluded)) opts%excluded=excluded
        end subroutine
    end subroutine
end module
