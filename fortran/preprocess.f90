! Mark inactive physical lines separately from the immutable source bytes.
module preprocessing
    use iso_fortran_env, only: error_unit, int64, int8
    use bulk_scanner, only: bom, scan_file, code_token, directive, bucket
    use conditions
    implicit none
    private
    public :: options, string, preprocess, read_source, macro_history, macro_table
    public :: validate_extensions, validate_macro, header_cache

    type string
        character(:), allocatable :: value
    end type
    ! Share only within one immutable set of input files. By default,
    ! independent library calls read includes afresh.
    type header_entry
        integer :: next=0
        character(:), allocatable :: path
        character, allocatable :: bytes(:)
    end type
    type header_cache
        private
        type(header_entry), allocatable :: headers(:)
        integer, allocatable :: heads(:)
        integer :: cached=0
        logical, public :: pinned=.false.
    end type
    type options
        type(header_cache), pointer :: cache=>null()
        integer :: log_unit=0
        type(environment) :: initial
        type(string), allocatable :: dirs(:)
        integer :: ndirs = 0
        logical :: enabled = .false., standard=.true.
    end type
    type branch
        logical :: parent, taken, otherwise
    end type
    type snapshot
        integer :: offset
        type(environment) :: env
    end type
    type macro_table
        type(snapshot), allocatable :: entries(:)
        integer :: used = 0
    contains
        procedure :: record
    end type
    type included_source
        integer :: offset
        character(:), allocatable :: path
        character, allocatable :: text(:), mask(:)
        type(macro_table) :: macros
    end type
    type, extends(macro_table) :: macro_history
        type(included_source), allocatable :: includes(:)
        integer :: included = 0, insertion = 0
        logical :: capture_headers = .false.
    end type
contains
    ! Only syntax consumers request snapshots. A nested include contributes
    ! its final environment at the following line of the original source.
    subroutine record(history,offset,env)
        class(macro_table), intent(inout) :: history
        integer, intent(in) :: offset
        type(environment), intent(in) :: env
        type(snapshot), allocatable :: larger(:)
        if (.not. allocated(history%entries)) allocate(history%entries(4))
        if (history%used == size(history%entries)) then
            allocate(larger(2*history%used))
            larger(:history%used) = history%entries
            call move_alloc(larger,history%entries)
        end if
        history%used = history%used+1
        history%entries(history%used)%offset = offset
        history%entries(history%used)%env = env
    end subroutine

    subroutine read_source(path, text)
        character(*), intent(in) :: path
        character, allocatable, intent(out) :: text(:)
        integer :: file, status
        integer(int64) :: bytes
        character(256) :: message
        open(newunit=file, file=path, status='old', action='read', access='stream', &
             form='unformatted', iostat=status, iomsg=message)
        if (status == 0) then
            inquire(unit=file, size=bytes)
            if (bytes < 0 .or. bytes > (huge(0)-1)/2) then
                status = 1
                message = 'unsupported file size'
            else
                allocate(text(bytes))
                read(file, iostat=status, iomsg=message) text
            end if
            close(file)
        end if
        if (status /= 0) then
            if (allocated(text)) deallocate(text)
            write(error_unit,'(a)') path//': '//trim(message)
        end if
    end subroutine

    ! Policy is separate from scanning. Negative ends mark continued string
    ! fragments, which may look like numbers but are still literal text.
    recursive subroutine validate_extensions(path,text,ends,kinds,raw,ok,origin)
        character(*), intent(in) :: path
        character, intent(in) :: text(:)
        integer, intent(in) :: ends(:)
        integer(int8), intent(in) :: kinds(:)
        logical, intent(in) :: raw
        logical, intent(out) :: ok
        integer, optional, intent(in) :: origin
        integer :: i,a,b,j,line,p,start,number
        logical :: numeric,joined,cleaned
        character(:), allocatable :: body
        ok=.true.
        line=1
        if (present(origin)) line=origin
        b=0
        numeric=.false.
        joined=.false.
        do i=1,size(ends)
            a=b+1
            b=abs(ends(i))
            if (b<a) cycle
            if (text(a)==achar(10).or.text(a)==achar(13)) then
                line=line+1
                if (.not.joined) numeric=.false.
                cycle
            end if
            if (ends(i)<0.or.kinds(i)/=code_token) cycle
            select case(text(a))
            case ('#')
                ! Configured preprocessing checks active definitions itself.
                if (.not.raw) cycle
                body=transfer(text(a+1:b),repeat(' ',b-a))
                j=i
                do while(len(body)>0.and.j+2<=size(ends))
                    if (body(len(body):)/=achar(92)) exit
                    if (kinds(j+2)/=directive) exit
                    j=j+2
                    body=body(:len(body)-1)//transfer(text(ends(j-1)+1:ends(j)),repeat(' ',ends(j)-ends(j-1)))
                end do
                if (scan(body,'qQ')==0) cycle
                call clean(body,cleaned)
                if (.not.cleaned) cycle
                body=adjustl(body)
                if (index(body,'define ')/=1) cycle
                call validate_macro(path,line,body(8:),ok)
                if (.not.ok) return
                cycle
            case ('&')
                joined=numeric
                cycle
            case (' ',achar(9),'!')
                if (.not.joined) numeric=.false.
                cycle
            case ('0':'9','.')
                if (text(a)=='.') then
                    numeric=.false.
                    if (a==b) cycle
                    if (text(a+1)<'0'.or.text(a+1)>'9') cycle
                end if
                numeric=.true.
                start=a
                number=line
            case ('q','Q')
                if (.not.joined.or..not.numeric) cycle
                if (b>a) then
                    if (index('0123456789',text(a+1))==0) cycle
                end if
            case default
                numeric=.false.
                joined=.false.
                cycle
            end select
            joined=.false.
            do p=a,b
                select case(text(p))
                case ('_','e','E','d','D')
                    numeric=.false.
                    exit
                case ('q','Q')
                    write(error_unit,'(a,i0,a,*(a))') path//':',number, &
                        ': Q exponent is a nonstandard Fortran extension: ',text(start:b)
                    ok=.false.
                    return
                end select
            end do
        end do
    end subroutine

    recursive subroutine validate_macro(path,line,body,ok)
        character(*), intent(in) :: path,body
        integer, intent(in) :: line
        logical, intent(out) :: ok
        character, allocatable :: bytes(:)
        integer, allocatable :: ends(:)
        integer(int8), allocatable :: kinds(:)
        integer :: n
        ok=.true.
        if (scan(body,'qQ')==0) return
        bytes=transfer(body,[' '])
        allocate(ends(2*len(body)+1),kinds(2*len(body)+1))
        n=scan_file(bytes,ends,.true.,kinds=kinds)
        if (n>0) call validate_extensions(path,bytes,ends(:n),kinds(:n),.false.,ok,line)
    end subroutine

    subroutine preprocess(config, path, text, ok, mask, history, capture_headers)
        type(options), intent(in) :: config
        character(*), intent(in) :: path
        character, contiguous, intent(in) :: text(:)
        character, intent(out) :: mask(:)
        type(macro_history), optional, intent(out) :: history
        logical, optional, intent(in) :: capture_headers
        logical, intent(out) :: ok
        type(environment) :: env
        env = config%initial
        mask = achar(0)
        if (present(history)) call history%record(0,env)
        if (present(history).and.present(capture_headers)) history%capture_headers=capture_headers
        call process(config, env, path, text, 0, ok, mask, history)
    end subroutine

    recursive subroutine process(config, env, path, text, level, ok, mask, history, local)
        type(options), intent(in) :: config
        type(environment), intent(inout) :: env
        character(*), intent(in) :: path
        character, contiguous, intent(in) :: text(:)
        character, optional, intent(inout) :: mask(:)
        type(macro_history), optional, intent(inout) :: history
        type(macro_table), optional, intent(inout) :: local
        integer, intent(in) :: level
        logical, intent(out) :: ok
        type(branch) :: stack(128)
        integer :: first, last, p, depth, number, n, j, next_line, start_line
        logical :: active, yes, changed
        character(:), allocatable :: line, key, arg

        ok = .true.
        depth = 0
        active = .true.
        changed = .true.
        number = 0
        first = 1
        if (size(text) >= 3) then
            if (transfer(text(:3),bom) == bom) first = 4
        end if
        do while (first <= size(text))
            number = number+1
            start_line = number
            last = first
            do while (last <= size(text))
                if (text(last) == achar(10) .or. text(last) == achar(13)) exit
                last = last+1
            end do
            next_line = last+1
            if (last < size(text)) then
                if (text(last) == achar(13) .and. text(last+1) == achar(10)) next_line = next_line+1
            end if
            p = first
            do while (p < last)
                if (text(p) /= ' ' .and. text(p) /= achar(9)) exit
                p = p+1
            end do
            if (present(mask) .and. .not. active) mask(first) = achar(1)
            if (p == last) then
                first = next_line
                cycle
            end if
            if (text(p) /= '#') then
                ! Most headers only define macros. Save a local snapshot
                ! only where active Fortran actually needs one.
                if (present(local).and.changed.and.active.and.text(p)/='!') then
                    call local%record(first-1,env)
                    changed=.false.
                end if
                first = next_line
                cycle
            end if
            if (present(mask)) mask(first) = achar(0)
            allocate(character(last-p-1) :: line)
            if (len(line) > 0) line(:) = transfer(text(p+1:last-1),line)
            first = next_line
            ! Splice before removing comments. Never modify the source or
            ! insert a separator: a splice can occur inside a single token.
            do while (len(line)>0)
                if (line(len(line):) /= achar(92)) exit
                if (first>size(text)) then
                    ok=.false.
                    exit
                end if
                number=number+1
                last=first
                do while (last<=size(text))
                    if (text(last)==achar(10).or.text(last)==achar(13)) exit
                    last=last+1
                end do
                line=line(:len(line)-1)//transfer(text(first:last-1),repeat(' ',last-first))
                first=last+1
                if (last<size(text)) then
                    if (text(last)==achar(13).and.text(last+1)==achar(10)) first=first+1
                end if
            end do
            if (.not.ok) exit
            call clean(line, ok)
            if (.not. ok) exit
            p = verify(line,whitespace)
            if (p == 0) then
                deallocate(line)
                cycle
            end if
            n = identifier(line(p:))
            key = line(p:p+n-1)
            j = verify(line(p+n:),whitespace)
            arg = ''
            if (j > 0) arg = trim(line(p+n+j-1:))
            deallocate(line)
            n = identifier(arg)
            select case (key)
            case ('if','ifdef','ifndef')
                if (depth == size(stack)) then
                    ok = .false.
                    exit
                end if
                yes = .false.
                if (active) then
                    if (key == 'if') then
                        call evaluate(env,arg,yes,ok)
                    else
                        ok = n > 0 .and. n == len(arg)
                        yes = env%lookup(arg) > 0
                        if (key == 'ifndef') yes = .not. yes
                    end if
                end if
                depth = depth+1
                stack(depth) = branch(active,yes,.false.)
                active = yes
            case ('elif','elifdef','elifndef','else')
                if (depth == 0) then
                    ok = .false.
                    exit
                end if
                if (stack(depth)%otherwise) then
                    ok = .false.
                    exit
                end if
                active = stack(depth)%parent .and. .not. stack(depth)%taken
                stack(depth)%otherwise = key == 'else'
                if (active) then
                    select case(key)
                    case ('elif')
                        call evaluate(env,arg,active,ok)
                    case ('elifdef','elifndef')
                        ok=n>0.and.n==len(arg)
                        active=env%lookup(arg)>0
                        if (key=='elifndef') active=.not.active
                    end select
                end if
                if (active) stack(depth)%taken = .true.
            case ('endif')
                if (depth == 0) then
                    ok = .false.
                    exit
                end if
                active = stack(depth)%parent
                depth = depth-1
            case default
                if (.not. active) cycle
                select case (key)
                case ('define')
                    ok = n > 0
                    if (ok.and.config%standard) then
                        call validate_macro(path,start_line,arg(n+1:),ok)
                        if (.not.ok) return
                    end if
                    if (ok) call env%define(arg(:n), arg(n+1:))
                case ('undef')
                    ok = n > 0 .and. n == len(arg)
                    if (ok) call env%undefine(arg)
                case ('include')
                    if (level==0.and.present(history)) history%insertion=first-1
                    call include_header(config,env,path,arg,level,ok,history)
                    if (.not. ok) then
                        write(error_unit,'(a,i0,2a)') path//':',number,': cannot process include ',arg
                        if (config%log_unit/=0) write(config%log_unit,'(a,i0,2a)') path//':',number,': cannot process include ',arg
                        return
                    end if
                case ('pragma','line','warning')
                    cycle
                case default
                    ok = .false.
                end select
                if (present(history).and.level==0.and.ok) call history%record(first-1,env)
                changed=.true.
            end select
            if (.not. ok) exit
        end do
        if (.not. ok) then
            write(error_unit,'(a,i0,a)') path//':',start_line,': invalid or unsupported preprocessor directive'
            if (config%log_unit/=0) write(config%log_unit,'(a,i0,a)') &
                path//':',start_line,': invalid or unsupported preprocessor directive'
        else if (depth /= 0) then
            write(error_unit,'(a,i0,a)') path//':',number,': missing #endif'
            if (config%log_unit/=0) write(config%log_unit,'(a,i0,a)') path//':',number,': missing #endif'
            ok = .false.
        end if
    end subroutine

    subroutine clean(line, ok)
        character(*), intent(inout) :: line
        logical, intent(out) :: ok
        integer :: i, j
        character :: quote
        ok = .true.
        quote = ' '
        i = 1
        do while (i <= len(line))
            if (quote /= ' ') then
                if (line(i:i) == quote) quote = ' '
            else if (line(i:i) == '"' .or. line(i:i) == "'") then
                quote = line(i:i)
            else if (line(i:i) == achar(9) .or. line(i:i) == achar(13)) then
                line(i:i) = ' '
            else if (i < len(line)) then
                if (line(i:i+1) == '//') then
                    line(i:) = ' '
                    exit
                else if (line(i:i+1) == '/*') then
                    j = index(line(i+2:),'*/')
                    if (j == 0) then
                        ok = .false.
                        return
                    end if
                    line(i:i+j+2) = ' '
                    i = i+j+2
                end if
            end if
            i = i+1
        end do
    end subroutine

    ! Called under file_io. Return a private copy so recursive processing
    ! runs outside the lock. Only pinned snapshots must keep all probes,
    ! including misses, until the last consumer has finished.
    subroutine load_header(path, header, found, cache)
        type(header_cache), optional, intent(inout) :: cache
        character(*), intent(in) :: path
        character, allocatable, intent(out) :: header(:)
        logical, intent(out) :: found
        type(header_entry), allocatable :: more(:)
        integer :: i,h

        if (present(cache)) then
            if (.not.allocated(cache%headers)) then
                allocate(cache%headers(32))
                allocate(cache%heads(65),source=0)
            end if
            h=bucket(path,size(cache%heads))
            i=cache%heads(h)
            do while(i/=0)
                if (cache%headers(i)%path /= path) then
                    i=cache%headers(i)%next
                    cycle
                end if
                found = allocated(cache%headers(i)%bytes)
                if (found) header = cache%headers(i)%bytes
                return
            end do
        end if
        inquire(file=path,exist=found)
        if (found) then
            call read_source(path,header)
            if (.not. allocated(header)) return
        end if
        ! Remember failed probes too, e.g. an earlier -I directory.
        if (.not.present(cache)) return
        if (.not.cache%pinned.and.found) then
            if (size(header)>65536) return
        end if
        if (cache%cached == size(cache%headers)) then
            if (.not.cache%pinned) return
            allocate(more(2*cache%cached))
            deallocate(cache%heads)
            allocate(cache%heads(2*size(more)+1),source=0)
            do i=1,cache%cached
                call move_alloc(cache%headers(i)%path,more(i)%path)
                call move_alloc(cache%headers(i)%bytes,more(i)%bytes)
                h=bucket(more(i)%path,size(cache%heads))
                more(i)%next=cache%heads(h)
                cache%heads(h)=i
            end do
            call move_alloc(more,cache%headers)
            h=bucket(path,size(cache%heads))
        end if
        i=cache%cached+1
        cache%cached=i
        cache%headers(i)%path = path
        cache%headers(i)%next=cache%heads(h)
        cache%heads(h)=i
        if (found) cache%headers(i)%bytes = header
    end subroutine

    recursive subroutine include_header(config, env, path, arg, level, ok, history)
        type(options), intent(in) :: config
        type(environment), intent(inout) :: env
        character(*), intent(in) :: path, arg
        integer, intent(in) :: level
        logical, intent(out) :: ok
        type(macro_history), optional, intent(inout) :: history
        type(included_source), allocatable :: more(:)
        type(macro_table) :: local
        character, allocatable :: header(:),mask(:)
        integer, allocatable :: ends(:)
        integer(int8), allocatable :: kinds(:)
        logical :: validate
        character(:), allocatable :: name, candidate
        integer :: i, n
        logical :: found,capture

        ok = .false.
        n = len(arg)
        if (n < 3 .or. level >= 64) return
        if (arg(1:1)//arg(n:n) /= '""' .and. arg(1:1)//arg(n:n) /= '<>') return
        name = arg(2:n-1)
        do i = 0, config%ndirs
            if (name(:1) == '/') then
                candidate = name
            else if (i == 0) then
                if (arg(1:1) == '<') cycle
                candidate = path(:index(path,'/',back=.true.))//name
            else
                candidate = config%dirs(i)%value//'/'//name
            end if
            !$omp critical(file_io)
            call load_header(candidate,header,found,config%cache)
            !$omp end critical(file_io)
            if (.not. found) cycle
            if (.not.allocated(header)) return
            capture=.false.
            if (present(history)) capture=history%capture_headers
            validate=config%standard.and.any(header=='q'.or.header=='Q')
            if (.not.capture.and..not.validate) then
                call process(config,env,candidate,header,level+1,ok)
                return
            end if
            ! Documentation may inspect declarations in headers separately.
            ! They never enter the main file's token or byte-offset arrays.
            allocate(mask(size(header)))
            mask=achar(0)
            if (capture) then
                call process(config,env,candidate,header,level+1,ok,mask,history,local)
            else
                call process(config,env,candidate,header,level+1,ok,mask)
            end if
            if (.not.ok) return
            if (validate) then
                allocate(ends(2*size(header)+1),kinds(2*size(header)+1))
                n=scan_file(header,ends,.true.,mask,kinds)
                if (n>0) call validate_extensions(candidate,header,ends(:n),kinds(:n),.false.,ok)
                if (.not.ok) return
            end if
            if (.not.capture) return
            if (local%used==0) return
            if (.not.allocated(history%includes)) allocate(history%includes(4))
            n=history%included
            if (n==size(history%includes)) then
                allocate(more(2*n))
                more(:n)=history%includes
                call move_alloc(more,history%includes)
            end if
            history%included=n+1
            associate(item=>history%includes(n+1))
                item%path=candidate
                item%offset=history%insertion
                item%macros%used=local%used
                call move_alloc(local%entries,item%macros%entries)
                call move_alloc(header,item%text)
                call move_alloc(mask,item%mask)
            end associate
            return
        end do
    end subroutine
end module
