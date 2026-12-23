! Mark inactive physical lines separately from the immutable source bytes.
module preprocessing
    use iso_fortran_env, only: error_unit, int64, int8
    use bulk_scanner, only: bom, scan_file, code_token, directive, bucket, fixed_form
    use conditions
    implicit none
    private
    public :: options, string, preprocess, read_source, macro_history, macro_table, macro_timeline
    public :: validate_extensions, validate_macro, header_cache, snapshot_id
    public :: clean

    ! A reproducible input fingerprint, independent of workspace addresses
    ! and worker order. It detects accidental reuse, not concurrent writes:
    ! replacement still compares every original byte.
    type snapshot_id
        private
        integer(int64) :: a=1,b=1
    contains
        procedure, non_overridable :: add_integer, add_string, add_bytes, matches
    end type
    ! An explicit default lets ifx construct enclosing types without
    ! requiring access to the private components of snapshot_id.
    type(snapshot_id), parameter, public :: initial_snapshot=snapshot_id()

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
        character(5) :: form='auto'
        character(16) :: cpp_mode='default'
        integer :: fixed_length=72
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
    type macro_event
        integer :: offset
        ! An unallocated replacement is #undef; an empty one is #define.
        type(macro) :: item
    end type
    type macro_table
        type(snapshot_id) :: inputs=initial_snapshot
        character(16) :: cpp_mode='default'
        type(macro_event), allocatable :: entries(:)
        logical :: configured=.false.
        integer :: used = 0
    contains
        procedure :: record
    end type
    type checkpoint
        integer :: offset, version
    end type
    ! Header byte offsets are local, but definitions belong to the
    ! translation unit. A version is the last visible global event.
    type macro_timeline
        type(checkpoint), allocatable :: points(:)
        integer :: used=0
    contains
        procedure :: mark
    end type
    type included_source
        integer :: offset
        ! Captures are in postorder. The subtree starts at first_child
        ! (the capture itself for a leaf); local_offset is in its parent.
        integer :: first_child,local_offset
        character(:), allocatable :: path
        character, allocatable :: text(:), mask(:)
        type(macro_timeline) :: timeline
    end type
    type, extends(macro_table) :: macro_history
        logical :: fixed=.false.
        integer :: fixed_length=72
        type(included_source), allocatable :: includes(:)
        integer :: included = 0, insertion = 0
        logical :: capture_headers = .false.
    end type
contains
    subroutine mark(self,offset,version)
        class(macro_timeline), intent(inout) :: self
        integer, intent(in) :: offset,version
        type(checkpoint), allocatable :: more(:)
        if (self%used>0) then
            if (self%points(self%used)%version==version) return
        else
            allocate(self%points(1))
        end if
        if (self%used==size(self%points)) then
            allocate(more(2*self%used))
            more(:self%used)=self%points
            call move_alloc(more,self%points)
        end if
        self%used=self%used+1
        self%points(self%used)=checkpoint(offset,version)
    end subroutine

    pure subroutine add_integer(self,value)
        class(snapshot_id), intent(inout) :: self
        integer, intent(in) :: value
        ! Keep products within signed 64-bit arithmetic.
        self%a=modulo(self%a*1000000007_int64+value,2147483647_int64)
        self%b=modulo(self%b*1000000009_int64+value,2147483629_int64)
    end subroutine

    pure subroutine add_string(self,value)
        class(snapshot_id), intent(inout) :: self
        character(*), intent(in) :: value
        integer :: i
        call self%add_integer(len(value))
        do i=1,len(value)
            call self%add_integer(iachar(value(i:i)))
        end do
    end subroutine

    pure subroutine add_bytes(self,bytes)
        class(snapshot_id), intent(inout) :: self
        character, intent(in) :: bytes(:)
        integer :: i,word
        call self%add_integer(size(bytes))
        ! TRANSFER of an array section can allocate a temporary per word.
        ! Pack explicitly, in the same order on either byte order.
        do i=1,size(bytes)-3,4
            word=ior(iachar(bytes(i)),shiftl(iachar(bytes(i+1)),8))
            word=ior(word,shiftl(iachar(bytes(i+2)),16))
            word=ior(word,shiftl(iachar(bytes(i+3)),24))
            call self%add_integer(word)
        end do
        do while(i<=size(bytes))
            call self%add_integer(iachar(bytes(i)))
            i=i+1
        end do
    end subroutine

    pure logical function matches(self,other)
        class(snapshot_id), intent(in) :: self
        type(snapshot_id), intent(in) :: other
        matches=self%a==other%a.and.self%b==other%b
    end function

    ! Preserve directive order even when several events take effect at
    ! the same byte (initial definitions and nested includes).
    subroutine record(history,offset,item)
        class(macro_table), intent(inout) :: history
        integer, intent(in) :: offset
        type(macro), intent(in) :: item
        type(macro_event), allocatable :: larger(:)
        if (.not. allocated(history%entries)) allocate(history%entries(4))
        if (history%used == size(history%entries)) then
            allocate(larger(2*history%used))
            larger(:history%used) = history%entries
            call move_alloc(larger,history%entries)
        end if
        history%used = history%used+1
        history%entries(history%used)%offset = offset
        history%entries(history%used)%item = item
        call history%inputs%add_integer(offset)
        call history%inputs%add_string(item%name)
        if (allocated(item%replacement)) then
            call history%inputs%add_integer(merge(1,0,item%function_like))
            call history%inputs%add_string(item%replacement)
        else
            call history%inputs%add_integer(-1)
        end if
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
    recursive subroutine validate_extensions(path,text,ends,kinds,raw,ok,origin,directives_only)
        logical, optional, intent(in) :: directives_only
        character(*), intent(in) :: path
        character, intent(in) :: text(:)
        integer, intent(in) :: ends(:)
        integer(int8), intent(in) :: kinds(:)
        logical, intent(in) :: raw
        logical, intent(out) :: ok
        integer, optional, intent(in) :: origin
        integer :: i,a,b,j,line,p,start,number
        logical :: numeric,joined,cleaned,only_cpp
        character(:), allocatable :: body
        ok=.true.
        only_cpp=.false.
        if (present(directives_only)) only_cpp=directives_only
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
            if (only_cpp) then
                if (kinds(i)/=directive.or.text(a)/='#') cycle
            else
                if (ends(i)<0.or.kinds(i)/=code_token) cycle
            end if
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
        integer :: i
        env = config%initial
        mask = achar(0)
        select case(config%cpp_mode)
        case ('default','traditional','paste')
        case default
            ok=.false.
            return
        end select
        if (present(history)) then
            history%configured=.true.
            history%cpp_mode=config%cpp_mode
            call history%inputs%add_string(trim(config%cpp_mode))
            call history%inputs%add_integer(config%ndirs)
            do i=1,config%ndirs
                call history%inputs%add_string(config%dirs(i)%value)
            end do
            call history%inputs%add_integer(env%used)
            do i=1,env%used
                call history%record(0,env%items(i))
            end do
        end if
        if (present(history).and.present(capture_headers)) history%capture_headers=capture_headers
        call process(config, env, path, text, 0, fixed_form(path,config%form), ok, mask, history)
    end subroutine

    recursive subroutine process(config, env, path, text, level, fixed, ok, mask, history, local)
        logical, intent(in) :: fixed
        type(options), intent(in) :: config
        type(environment), intent(inout) :: env
        character(*), intent(in) :: path
        character, contiguous, intent(in) :: text(:)
        character, optional, intent(inout) :: mask(:)
        type(macro_history), optional, intent(inout) :: history
        type(macro_timeline), optional, intent(inout) :: local
        integer, intent(in) :: level
        logical, intent(out) :: ok
        type(branch) :: stack(128)
        integer :: first, last, p, depth, number, n, j, next_line, start_line, slot, offset,directive_start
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
            if (text(p) /= '#'.or.(fixed.and.p==first+5)) then
                ! A nested include may advance the global version many
                ! times before the next active line in this header.
                if (present(local).and.changed.and.active.and.text(p)/='!') then
                    call local%mark(first-1,history%used)
                    changed=.false.
                end if
                first = next_line
                cycle
            end if
            if (present(mask)) mask(first) = achar(0)
            directive_start=p-1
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
                offset=first-1
                if (level>0.and.present(history)) offset=history%insertion
                select case (key)
                case ('define')
                    ok = n > 0
                    if (ok.and.config%standard) then
                        call validate_macro(path,start_line,arg(n+1:),ok)
                        if (.not.ok) return
                    end if
                    if (ok) then
                        call env%define(arg(:n), arg(n+1:),slot)
                        if (present(history)) call history%record(offset,env%items(slot))
                    end if
                case ('undef')
                    ok = n > 0 .and. n == len(arg)
                    if (ok) then
                        call env%undefine(arg)
                        if (present(history)) call history%record(offset,macro(name=arg))
                    end if
                case ('include')
                    if (level==0.and.present(history)) history%insertion=first-1
                    call include_header(config,env,path,arg,level,directive_start,fixed,ok,history)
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

    recursive subroutine include_header(config, env, path, arg, level, directive_start, fixed, ok, history)
        logical, intent(in) :: fixed
        integer, intent(in) :: directive_start
        type(options), intent(in) :: config
        type(environment), intent(inout) :: env
        character(*), intent(in) :: path, arg
        integer, intent(in) :: level
        logical, intent(out) :: ok
        type(macro_history), optional, intent(inout) :: history
        type(included_source), allocatable :: more(:)
        type(macro_timeline) :: local
        character, allocatable :: header(:),mask(:)
        integer, allocatable :: ends(:)
        integer(int8), allocatable :: kinds(:)
        logical :: validate
        character(:), allocatable :: name, candidate
        integer :: i, n,first_child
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
            if (present(history)) then
                capture=history%capture_headers
                call history%inputs%add_string(candidate)
                call history%inputs%add_bytes(header)
            end if
            ! Fixed-form headers are checked by their own scanner when
            ! indexed. A free-form scan would mistake comments for code.
            validate=config%standard.and..not.fixed.and.any(header=='q'.or.header=='Q')
            if (.not.capture.and..not.validate) then
                call process(config,env,candidate,header,level+1,fixed,ok,history=history)
                return
            end if
            ! Documentation may inspect declarations in headers separately.
            ! They never enter the main file's token or byte-offset arrays.
            allocate(mask(size(header)))
            mask=achar(0)
            if (capture) then
                first_child=history%included+1
                call process(config,env,candidate,header,level+1,fixed,ok,mask,history,local)
            else
                call process(config,env,candidate,header,level+1,fixed,ok,mask,history)
            end if
            if (.not.ok) return
            if (validate) then
                allocate(ends(2*size(header)+1),kinds(2*size(header)+1))
                n=scan_file(header,ends,.true.,mask,kinds)
                if (n>0) call validate_extensions(candidate,header,ends(:n),kinds(:n),.false.,ok)
                if (.not.ok) return
            end if
            if (.not.capture) return
            if (local%used==0.and.history%included<first_child) return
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
                item%first_child=first_child
                item%local_offset=directive_start
                item%offset=history%insertion
                item%timeline%used=local%used
                call move_alloc(local%points,item%timeline%points)
                call move_alloc(header,item%text)
                call move_alloc(mask,item%mask)
            end associate
            return
        end do
    end subroutine
end module
