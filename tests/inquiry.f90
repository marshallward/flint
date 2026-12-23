program test_inquiry
    use flint_source, only: source_file, token, liminal, source_fragment, options
    implicit none
    character(*), parameter :: nl=achar(10),crlf=achar(13)//nl
    character(*), parameter :: inside='a& ! in name'//crlf//'! inside'//crlf//'  &bc'
    character(*), parameter :: sample='! header'//crlf//'  '//inside//'=1; x=2 ! tail'
    type(source_file), target :: file
    type(token) :: t
    type(liminal) :: g
    type(source_fragment) :: part
    type(options) :: config
    logical :: ok
    integer :: comments,i

    call check('empty.f90','')
    call check('notes.f90','! only'//crlf)
    if (file%token_count()/=0) error stop 'Unexpected code'
    call check('sample.f90',sample)
    if (file%token_count()/=6.or.file%statement_count()/=2) error stop 'Logical counts'
    t=file%token(1)
    if (t%line()/=2.or.t%column()/=3) error stop 'CRLF location'
    if (t%spelling()/='abc'.or.t%text()/=inside) error stop 'Continued name'
    g=t%before()
    if (g%count()/=3) error stop 'Leading gap'
    part=g%fragment(1)
    if (.not.part%is_comment().or.part%text()/='! header') error stop 'Header'
    g=t%after()
    if (g%count()/=0.or.len(g%text())/=0) error stop 'Adjacent tokens'
    comments=0
    call file%visit_comments(visit)
    if (comments/=4) error stop 'Missing physical comments'
    call check('cards.f',"      S='a"//nl//"     +b'"//nl//'      END')
    t=file%token(3)
    if (t%spelling()/="'a"//repeat(' ',62)//"b'") error stop 'Padded spelling'
    t=file%token(4)
    if (t%line()/=3.or.t%column()/=7) error stop 'Shifted location'
    config%enabled=.true.
    call check('branch.F90','#if 0'//nl//'hidden'//nl//'#endif'//nl//'visible')
    if (file%token_count()/=1) error stop 'Inactive tokens'
    g=file%gap(0)
    part=g%fragment(3)
    if (.not.part%inactive().or.part%text()/='hidden') error stop 'Inactive text'
    call file%load('tests/fixed/loops.f',ok)
    if (.not.ok) error stop 'Load'
    comments=0
    call file%visit_comments(visit)
    if (comments/=2) error stop 'Fixed comments'
contains
    subroutine visit(piece)
        type(source_fragment), intent(in) :: piece
        if (piece%kind()/='comment') error stop 'Visitor filter'
        comments=comments+1
    end subroutine

    subroutine check(path,original)
        character(*), intent(in) :: path,original
        character(:), allocatable :: physical,logical_bytes,pieces
        type(liminal) :: next
        integer :: j
        call file%load_string(path,original,ok,config)
        if (.not.ok) error stop 'Analysis'
        physical=''
        do i=1,file%fragment_count()
            part=file%fragment(i)
            physical=physical//part%text()
        end do
        g=file%gap(0)
        logical_bytes=g%text()
        do i=1,file%token_count()
            t=file%token(i)
            next=t%before()
            if (any(next%offsets()/=g%offsets())) error stop 'Unshared gap'
            g=t%after()
            logical_bytes=logical_bytes//t%text()//g%text()
        end do
        do i=0,file%token_count()
            g=file%gap(i)
            pieces=''
            do j=1,g%count()
                part=g%fragment(j)
                pieces=pieces//part%text()
            end do
            if (pieces/=g%text().or.len(pieces)/=len(g%text())) error stop 'Gap fragments'
        end do
        if (physical/=original.or.len(physical)/=len(original)) error stop 'Physical round trip'
        if (logical_bytes/=original.or.len(logical_bytes)/=len(original)) error stop 'Token round trip'
    end subroutine
end program
