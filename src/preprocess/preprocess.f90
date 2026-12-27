! Mark inactive physical lines separately from the immutable source bytes.
module preprocessing
    use string_values, only: string
    use iso_fortran_env, only: error_unit, int8
    use bulk_scanner, only: bom, scan_file, fixed_form
    use conditions, only: environment, macro, identifier, evaluate, whitespace
    use macro_records, only: snapshot_id, initial_snapshot, macro_table, macro_timeline, macro_history, included_source
    use macro_records, only: cpp_mode_label
    use source_input, only: header_cache, read_source, load_header
    use source_selection, only: select_source, line_breaks
    use directive_text, only: clean, validate_macro, validate_extensions
    implicit none
    private
    public :: options, string, preprocess, read_source, macro_history, macro_table, macro_timeline, header_search
    public :: validate_extensions, validate_macro, header_cache, snapshot_id
    public :: clean, initial_snapshot

    ! Optional last resort after the including directory and explicit -I
    ! paths. Library clients without a source tree keep normal CPP lookup.
    type, abstract :: header_search
    contains
        procedure(search_header), deferred :: resolve
    end type
    abstract interface
        subroutine search_header(self,name,path,ok)
            import header_search
            class(header_search), intent(in) :: self
            character(*), intent(in) :: name
            character(:), allocatable, intent(out) :: path
            logical, intent(out) :: ok
        end subroutine
    end interface
    type options
        character(5) :: form='auto'
        character(16) :: cpp_mode='default'
        integer :: fixed_length=72
        type(header_cache), pointer :: cache=>null()
        class(header_search), pointer :: search=>null()
        integer :: log_unit=0
        type(environment) :: initial
        type(string), allocatable :: dirs(:)
        integer :: ndirs = 0
        logical :: enabled = .false., standard=.true., openmp=.false.
        logical :: keep_empty_headers=.false.
    end type
    type branch
        logical :: parent, taken, otherwise
    end type
contains
    subroutine preprocess(config, path, text, ok, mask, history, capture_headers, selected)
        type(options), intent(in) :: config
        character(*), intent(in) :: path
        character, contiguous, intent(in) :: text(:)
        character, intent(out) :: mask(:)
        type(macro_history), optional, intent(out) :: history
        logical, optional, intent(in) :: capture_headers
        character, allocatable, optional, intent(out) :: selected(:)
        character, allocatable :: input(:)
        logical :: fixed
        logical, intent(out) :: ok
        type(environment) :: env
        integer :: i, mode
        env = config%initial
        mask = achar(0)
        mode = findloc(cpp_mode_label, config%cpp_mode, dim=1)
        if (mode == 0) then
            ok=.false.
            return
        end if
        if (present(history)) then
            history%configured=.true.
            history%cpp_mode=mode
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
        fixed=fixed_form(path,config%form)
        call select_source(path,text,.true.,config%openmp,fixed,input,ok)
        if (.not.ok) return
        call process(config,env,path,text,0,fixed,ok,mask,history,selected=input)
        if (present(selected)) call move_alloc(input,selected)
    end subroutine

    recursive subroutine process(config, env, path, original, level, fixed, ok, mask, history, local, selected)
        logical, intent(in) :: fixed
        type(options), intent(in) :: config
        type(environment), intent(inout) :: env
        character(*), intent(in) :: path
        character, contiguous, target, intent(in) :: original(:)
        character, contiguous, target, optional, intent(in) :: selected(:)
        character, contiguous, pointer :: text(:)
        character, optional, intent(inout) :: mask(:)
        type(macro_history), optional, intent(inout) :: history
        type(macro_timeline), optional, intent(inout) :: local
        integer, intent(in) :: level
        logical, intent(out) :: ok
        type(branch) :: stack(128)
        integer :: first, last, p, depth, number, n, j, next_line, start_line, slot, offset,directive_start
        logical :: active, yes, changed
        character(:), allocatable :: line, key, arg

        text=>original
        if (present(selected)) text=>selected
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
            if (present(selected)) number=number+line_breaks(original(first:last-1))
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
                if (present(selected)) number=number+line_breaks(original(first:last-1))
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
        character, allocatable, target :: header(:),selected(:)
        character, contiguous, pointer :: input(:)
        character, allocatable :: mask(:)
        integer, allocatable :: ends(:)
        integer(int8), allocatable :: kinds(:)
        logical :: validate
        character(:), allocatable :: name, candidate
        integer :: i, n,first_child
        logical :: found,capture,unique

        ok = .false.
        n = len(arg)
        if (n < 3 .or. level >= 64) return
        if (arg(1:1)//arg(n:n) /= '""' .and. arg(1:1)//arg(n:n) /= '<>') return
        name = arg(2:n-1)
        do i = 0, config%ndirs+1
            if (name(:1) == '/') then
                if (i>0) return
                candidate = name
            else if (i == 0) then
                if (arg(1:1) == '<') cycle
                candidate = path(:index(path,'/',back=.true.))//name
            else if (i<=config%ndirs) then
                candidate = config%dirs(i)%value//'/'//name
            else
                if (.not.associated(config%search)) return
                call config%search%resolve(name,candidate,unique)
                if (.not.unique.or..not.allocated(candidate)) return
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
            call select_source(candidate,header,.true.,config%openmp,fixed,selected,ok)
            if (.not.ok) return
            input=>header
            if (allocated(selected)) input=>selected
            ! Fixed-form headers are checked by their own scanner when
            ! indexed. A free-form scan would mistake comments for code.
            validate=config%standard.and..not.fixed.and.any(header=='q'.or.header=='Q')
            if (.not.capture.and..not.validate) then
                call process(config,env,candidate,header,level+1,fixed,ok,history=history,selected=selected)
                return
            end if
            ! Documentation may inspect declarations in headers separately.
            ! They never enter the main file's token or byte-offset arrays.
            allocate(mask(size(header)))
            mask=achar(0)
            if (capture) then
                first_child=history%included+1
                call process(config,env,candidate,header,level+1,fixed,ok,mask,history,local,selected)
            else
                call process(config,env,candidate,header,level+1,fixed,ok,mask,history,selected=selected)
            end if
            if (.not.ok) return
            if (validate) then
                allocate(ends(2*size(header)+1),kinds(2*size(header)+1))
                n=scan_file(input,ends,.true.,mask,kinds)
                if (n>0) call validate_extensions(candidate,input,ends(:n),kinds(:n),.false.,ok,physical=header)
                if (.not.ok) return
            end if
            if (.not.capture) return
            if (.not.config%keep_empty_headers.and.local%used==0.and.history%included<first_child) return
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
                call move_alloc(selected,item%selected)
                call move_alloc(mask,item%mask)
            end associate
            return
        end do
    end subroutine
end module
