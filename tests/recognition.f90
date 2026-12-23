! Independent statement recognition tests. Snippets exercise syntax,
! without requiring a linkable program, a project tree or a CLI renderer.
program test_recognition
    use iso_fortran_env, only: error_unit
    use frontend, only: source_file, analysis_request, analyze_buffer
    use preprocessing, only: options
    use syntax, only: statement, classify, classify_head, action_kind
    use flint_statements, only: stmt_block, stmt_continue, stmt_end_block_data, stmt_label, stmt_type_parameter
    use flint_statements, only: stmt_count, stmt_other
    implicit none
    type(source_file) :: file
    type(statement), allocatable :: st(:)
    character, parameter :: nl=new_line(' ')
    character(16), parameter :: keywords(*)=[character(16):: &
        'allocate','deallocate','nullify','read','write','print','open','close','inquire','wait','flush', &
        'endfile','backspace','rewind','call','continue','cycle','exit','return','stop','goto','error','go', &
        'sync','event','lock','unlock','form','fail','notify','if','where','forall','do','select','change', &
        'intent','common','equivalence','dimension','save','entry','target','pointer','bind','enumerator', &
        'type','class','real','external','parameter','block','end','enddo','then','errorstop','syncall']
    integer :: i

    do i = stmt_other, stmt_count - 1
        if (len_trim(stmt_label(i)) == 0) error stop 'Empty statement label'
        if (any(stmt_label(:i-1) == stmt_label(i))) error stop 'Duplicate statement label'
    end do

    ! Executable actions: each is tested both alone and behind an IF.
    call action('allocate','ALLoCate(real(kind=wp) :: a(n),stat=status)')
    call action('deallocate','deallocate(a,b,errmsg=why)')
    call action('nullify','nullify(node%next)')
    call action('open','open(newunit=u,file=path)')
    call action('close','close(unit=u)')
    call action('read','read *, x')
    call action('read','read(u,*,end=10) a')
    call action('write','write(unit=u,fmt="(i0)") size(a)')
    call action('print','print "(a)", "end if"')
    call action('inquire','inquire(iolength=n) a')
    call action('flush','flush 10')
    call action('wait','wait(unit=u,id=id)')
    call action('rewind','rewind(u)')
    call action('backspace','backspace 10')
    call action('endfile','end file u')
    call action('endfile','endfile(unit=u)')
    call action('goto','go to 20')
    call action('goto','goto (10,20,30), k')
    call action('continue','continue')
    call action('cycle','cycle outer')
    call action('exit','exit')
    call action('return','return')
    call action('stop','stop 1')
    call action('error-stop','error stop "bad input"')
    call action('error-stop','ERRORSTOP 2')
    call action('call','call work(x)')
    call action('assignment','read(index(abc,"x"))%value = 3')
    call action('assignment','then => current')
    call action('sync-all','sync all')
    call action('sync-all','syncall(stat=i)')
    call action('sync-images','sync images(*)')
    call action('sync-images','syncimages(2)')
    call action('sync-memory','sync memory')
    call action('sync-team','sync team(team)')
    call action('event-post','event post(done[2])')
    call action('event-wait','eventwait(done)')
    call action('notify-wait','notify wait(done)')
    call action('form-team','form team(k,team)')
    call action('fail-image','fail image')
    call action('lock','lock(mutex[1])')
    call action('unlock','unlock(mutex[1])')

    ! Standalone specifications are not type declaration statements.
    call single('allocatable','allocatable a(:)')
    call single('asynchronous','asynchronous :: a')
    call single('bind','bind(c) :: x')
    call single('codimension','codimension :: a[*]')
    call single('common','common /state/ x, y')
    call single('contiguous','contiguous :: p')
    call single('dimension','dimension a(n)')
    call single('equivalence','equivalence (a,b(1))')
    call single('external','external f')
    call single('intent','intent(inout) :: x')
    call single('intrinsic','intrinsic :: abs')
    call single('optional','optional :: arg')
    call single('pointer','pointer :: a(:)')
    call single('protected','protected :: x')
    call single('save','save')
    call single('sequence','sequence')
    call single('target','target :: x')
    call single('value','value :: n')
    call single('volatile','volatile :: buffer')
    call single('enumerator','enumerator :: first=1, second')
    call single('entry','entry alternate(x)')
    call single('format','100 format(2f10.3)')
    call single('declaration','integer, save, target :: read')
    call single('declaration','real, allocatable :: a(:)')
    call single('if-stmt','42 IF (a(b(1))) & ! comment'//nl//' & write (*,*) a')
    call action('arithmetic-if','if (f(x)) 10,20,30')
    call single('if-stmt','if (flag) print *, a, b')
    call single('where-stmt','where(a>0) a=0')
    call single('forall-stmt','forall(i=1:n, mask(i)) a(i)=i')

    ! Fortran keywords are not reserved. Exercise the full designator
    ! path as well as immediate assignment and pointer association.
    do i=1,size(keywords)
        call single('assignment',trim(keywords(i))//' = 2')
        call single('assignment',trim(keywords(i))//'(i)%part(1:n) => buf')
    end do
    call single('other','sync invalid')
    call single('other','error report')
    call single('other','eventually(x)')
    call single('other','allocate_something_long(x)')
    call single('other','if (broken')

    call construct('if','if (ok) then','if (b) return','if-stmt','end if')
    call construct('where','where (mask)','where (valid) x=y','where-stmt','endwhere')
    call construct('forall','forall (i=1:n)','forall (j=1:m) a(i,j)=0','forall-stmt','end forall')
    call construct('do','outer: do i=1,n','cycle outer','cycle','end do outer')
    call construct('do','do while (ready)','exit','exit','enddo')
    call construct('do','do concurrent(i=1:n)','a(i)=i','assignment','end do')
    call construct('select','select case(i)','case default','guard','end select')
    call construct('select','select type(x)','class default','guard','endselect')
    call construct('select','selectrank(x)','rank(*)','guard','end select')
    call construct('change','change team(t)','sync all','sync-all','end team')
    call construct('enum','enum, bind(c)','enumerator :: red','enumerator','end enum')
    call construct('enumeration','enumeration type :: colour','enumerator :: blue','enumerator','end enumeration type')
    call scan('do 100 i=1,n; do 100 j=1,m; 100 continue; return',4)
    if (any(st(1:2)%closing /= 3) .or. st(3)%kind /= stmt_continue .or. st(4)%parent /= 0) error stop 'Shared DO label'
    call scan('block data init; common /c/ x; end block data init; print *,1; end',5)
    call expect('block data',st(1)%kind,'block-data')
    call expect('end block data',st(3)%kind,'end-block-data')
    if (st(1)%closing/=3.or.st(4)%scope<=5) error stop 'BLOCK DATA and headerless main'
    call scan('blockdata; end',2)
    if (st(1)%closing /= 2 .or. st(2)%kind /= stmt_end_block_data) error stop 'Bare END in BLOCK DATA'
    call scan('data: block; x=1; end block data',3)
    if (st(1)%kind /= stmt_block .or. st(1)%closing /= 3) error stop 'Named BLOCK'
    call scan('type :: string(k,n); integer,kind :: k; integer(k),len :: n; end type',4)
    if (any(st(2:3)%kind /= stmt_type_parameter)) error stop 'Type parameter definition'
contains
    subroutine scan(code,n)
        character(*), intent(in) :: code
        integer, intent(in) :: n
        logical :: ok
        file%text=transfer(code,[' '])
        call analyze_buffer('recognition.f90',options(),analysis_request(semantic=.true.),file,ok)
        if (.not.ok) error stop 'Cannot scan recognition input'
        associate(v=>file%index%view)
            if (size(v%stmt)/=n+1) then
                write(error_unit,*) 'Unexpected statement count: ',code
                error stop
            end if
            call classify(v%text,v%lo,v%hi,v%hash,v%stmt,v%units,st)
        end associate
    end subroutine

    subroutine expect(code,actual,expected)
        character(*), intent(in) :: code,expected
        integer, intent(in) :: actual
        if (stmt_label(actual) == expected) return
        write(error_unit,*) code,': expected ',expected,', got ',stmt_label(actual)
        error stop
    end subroutine

    subroutine single(kind,code)
        character(*), intent(in) :: kind,code
        call scan(code,1)
        call expect(code,st(1)%kind,kind)
        if (st(1)%opens.or.st(1)%closing/=0) error stop 'Unexpected construct'
    end subroutine

    subroutine action(kind,code)
        character(*), intent(in) :: kind,code
        call single(kind,code)
        call single('if-stmt','if (f(i, g(j))) '//code)
        if (st(1)%action==0) error stop 'Missing IF action'
        associate(v=>file%index%view)
            call expect(code,st(1)%action_kind,kind)
            call expect(code,action_kind(classify_head(v%text,v%lo,v%hi,v%hash,st(1)%action,v%stmt(2))),kind)
        end associate
    end subroutine

    subroutine construct(kind,opening,body,inner,closing)
        character(*), intent(in) :: kind,opening,body,inner,closing
        call scan(opening//'; '//body//'; '//closing//'; x=0',4)
        call expect(opening,st(1)%kind,kind)
        call expect(body,st(2)%kind,inner)
        call expect(closing,st(3)%kind,'end-construct')
        if (.not.st(1)%opens.or.st(1)%closing/=3.or.st(2)%opens) error stop 'Wrong construct pairing'
        if (st(2)%parent/=1.or.st(4)%parent/=0) error stop 'Leaked construct'
    end subroutine
end program
