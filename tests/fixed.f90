program test_fixed
    use frontend, only: source_file,analysis_request,analyze_buffer,logical_tokens,token_view
    use preprocessing, only: options,snapshot_id
    use expansion, only: occurrence_set
    use bulk_scanner, only: bom,comment,continuation_mark,initial_mark,sequence_field,inactive_bit
    use syntax, only: statement,classify
    use flint_statements, only: stmt_assignment, stmt_declaration, stmt_do, stmt_function, stmt_module
    implicit none
    character(*), parameter :: nl=achar(10),crlf=achar(13)//nl,tab=achar(9),six='      '
    type(source_file), target :: source
    type(options) :: config
    type(token_view) :: logical_view
    type(statement), allocatable :: st(:)
    type(snapshot_id) :: snapshot
    type(occurrence_set) :: hits
    integer :: i,t

    call check(bom//'C comment'//crlf//'      P R O G R A M T E S T'//crlf// &
        '     0I N T E G E R I, S U M'//crlf//'      DO 10 I = 1, 10'//crlf// &
        '      S U'//crlf//'* inside name'//crlf//crlf//'     ! M = SU M + 1 . 0 D'//crlf// &
        tab//'1 - 3 ! comment'//crlf//' 1 0  CONTINUE'//crlf//'      DO 10 I = 1.10; END')
    if (st(1)%closing /= 7 .or. st(3)%kind /= stmt_do .or. st(3)%closing /= 5) error stop 'DO and program pairing'
    if (st(6)%kind /= stmt_assignment) error stop 'Decimal point versus comma'
    call tokens(1,'PROGRAM TEST')
    call tokens(3,'DO 10 I = 1 , 10')
    call tokens(4,'SUM = SUM + 1.0D-3')
    call tokens(5,'10 CONTINUE')
    call tokens(6,'DO10I = 1.10')
    associate(idx=>source%index)
        if (count(idx%kinds(:idx%lexemes)==comment)/=3) error stop 'Comments'
        if (count(idx%kinds(:idx%lexemes)==continuation_mark)/=2) error stop 'Continuations'
        if (count(idx%kinds(:idx%lexemes)==initial_mark)/=1) error stop 'Zero marker'
    end associate

    call check('      A = 1'//repeat(' ',61)//'00230000'//nl//'      END')
    call tokens(1,'A = 1')
    if (.not.any(source%index%kinds(:source%index%lexemes)==sequence_field)) error stop 'Missing sequence'
    config%fixed_length=132
    call check('      A = 1'//repeat(' ',61)//'+2')
    call tokens(1,'A = 1 + 2')
    config%fixed_length=0
    call check("      S='a"//nl//"     + b!;''c'")
    call tokens(1,"S = 'a b!;''c'")
    config%fixed_length=72
    call check("   20 FORMAT(7HA !;' B,I2)"//nl//'      END')
    call tokens(1,"20 FORMAT ( 7HA !;' B , I2 )")
    call check('      MODULE FUNCTIONS'//nl//'      INTEGER FUNCTION_TABLE(3),DEFAULTS'//nl// &
        '      CONTAINS'//nl//'      REAL*8 FUNCTION NAME(X)'//nl//'      END FUNCTION NAME'//nl// &
        '      END MODULE FUNCTIONS')
    if (st(1)%kind /= stmt_module .or. st(1)%closing /= 6) error stop 'Module name'
    if (st(2)%kind /= stmt_declaration .or. st(4)%kind /= stmt_function) error stop 'Typed function ambiguity'
    call tokens(2,'INTEGER FUNCTION_TABLE ( 3 ) , DEFAULTS')

    config%enabled=.true.
    call check('      I=1+'//nl//'     #2')
    call tokens(1,'I = 1 + 2')
    call check("#define TWICE(x) x+x"//nl//"      S='a"//nl//"   ! ignored"//nl//"     +b'"//nl// &
        '#if 0'//nl//'this is not Fortran'//nl//'#endif'//nl//'      I=TWICE(K)'//nl//'      END')
    call tokens(1,"S = 'a"//repeat(' ',62)//"b'")
    call tokens(2,'I = K + K')
    if (.not.any(source%index%kinds(:source%index%lexemes)>=inactive_bit)) error stop 'Missing inactive line'
    associate(v=>source%index%view)
        t=v%stmt(2)+3
        if (v%source_hi(t)-v%source_lo(t)/=8) error stop 'Invocation after padding'
        i=v%source_hi(t)-2
        call v%occurrences(2,i,i+1,hits)
        if (.not.allocated(hits%tokens)) error stop 'Missing actual'
        if (size(hits%tokens)/=2) error stop 'Repeated actual after padding'
    end associate

    call check('      END')
    snapshot=source%index%view%snapshot
    config%form='free'
    call check('      END')
    if (source%index%fixed.or.snapshot%matches(source%index%view%snapshot)) error stop 'Stale form'
contains
    subroutine check(bytes)
        character(*), intent(in) :: bytes
        logical :: ok
        integer :: j
        source%text=transfer(bytes,' ',len(bytes))
        call analyze_buffer('test.F',config,analysis_request(physical_units=.true.,semantic=.true.),source,ok)
        if (.not.ok) error stop 'Fixed analysis failed'
        if (any(source%text/=transfer(bytes,' ',len(bytes)))) error stop 'Changed source'
        call logical_tokens(source%text,source%index,logical_view)
        associate(idx=>source%index,v=>source%index%view)
            if (idx%ends(idx%lexemes)/=len(bytes)) error stop 'Truncated source'
            do j=2,idx%lexemes
                if (idx%ends(j)<=idx%ends(j-1)) error stop 'Invalid physical boundaries'
            end do
            if (any(logical_view%source_hi>len(bytes))) error stop 'Physical extent'
            if (any(v%source_lo<0.or.v%source_hi>len(bytes))) error stop 'Semantic extent'
            call classify(v%text,v%lo,v%hi,v%hash,v%stmt,v%units,st)
        end associate
    end subroutine
    subroutine tokens(s,expected)
        integer, intent(in) :: s
        character(*), intent(in) :: expected
        character(:), allocatable :: actual
        integer :: j
        actual=''
        associate(v=>source%index%view)
            do j=v%stmt(s)+1,v%stmt(s+1)
                if (len(actual)>0) actual=actual//' '
                actual=actual//transfer(v%text(v%lo(j)+1:v%hi(j)),repeat(' ',v%hi(j)-v%lo(j)))
            end do
        end associate
        if (actual/=expected) then
            print '(a)',actual,expected
            error stop 'Fixed token mismatch'
        end if
    end subroutine
end program
