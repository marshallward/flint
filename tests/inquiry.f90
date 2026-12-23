program test_inquiry
    use flint_lexical, only: lexical_form
    use flint_source, only: source_file, token, liminal, source_fragment, options, name_search, name_match
    use flint_source, only: source_outline, outline_entry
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
    type(lexical_form) :: form

    call check('lex.f90',"00001 x=1.25E&"//nl//"&-02_Wp; b; '101'; .TRUE._LK; Z'Af'; ''")
    t=file%token(1)
    call t%lexical(form,label=.true.)
    if (form%rule/=611.or.form%constraint/=0) error stop 'Label'
    call t%lexical(form)
    if (form%rule/=708) error stop 'Integer in non-label context'
    t=file%token(4)
    call t%lexical(form)
    if (form%rule/=714.or.form%body%last/=4.or.form%exponent_letter%first/=5.or. &
        form%exponent%first/=6.or.form%exponent%last/=8.or.form%kind_param%first/=10.or. &
        form%kind_param%last/=11) error stop 'Continued real parts'
    t=file%token(5)
    call t%lexical(form)
    if (form%rule/=603.or.form%last/=5) error stop 'BOZ across statements'
    t=file%token(7)
    call t%lexical(form)
    if (form%rule/=725.or.form%kind_param%token/=8.or.form%kind_param%first/=2) error stop 'Logical kind'
    t=file%token(9)
    call t%lexical(form)
    if (form%rule/=775.or.form%body%token/=10.or.form%radix/=16) error stop 'Hex body'
    t=file%token(11)
    call t%lexical(form)
    if (form%rule/=724.or.form%body%first<=form%body%last) error stop 'Empty string'
    call check('names.f90','00000; 123456; '//repeat('a',64)//'; _CPP; .foo.; .NE.; **')
    do i=1,7
        t=file%token(i)
        call t%lexical(form,label=i<=2)
        select case(i)
        case(1)
            if (form%constraint/=603) error stop 'Zero label'
        case(2)
            if (form%rule/=0) error stop 'Long label'
        case(3)
            if (form%constraint/=601) error stop 'Name length'
        case(4)
            if (.not.form%extension) error stop 'CPP identifier'
        case(5)
            if (form%rule/=609) error stop 'Defined operator'
        case default
            if (form%rule/=608) error stop 'Intrinsic operator'
        end select
    end do

    call check('empty.f90','')
    if (file%line_count()/=0) error stop 'Empty file'
    call check('notes.f90','! only'//crlf)
    if (file%line_count()/=1.or.file%line_text(1)/='! only') error stop 'CRLF ending'
    if (file%token_count()/=0) error stop 'Unexpected code'
    call check('sample.f90',sample)
    if (file%token_count()/=6.or.file%statement_count()/=2) error stop 'Logical counts'
    t=file%token(1)
    if (t%line()/=2.or.t%column()/=3) error stop 'CRLF location'
    if (t%spelling()/='abc'.or.t%text()/=inside) error stop 'Continued name'
    if (.not.t%matches('AbC').or.t%matches('ab')) error stop 'Whole name matching'
    g=t%before()
    if (g%count()/=3) error stop 'Leading gap'
    part=g%fragment(1)
    if (.not.part%is_comment().or.part%text()/='! header') error stop 'Header'
    g=t%after()
    if (g%count()/=0.or.len(g%text())/=0) error stop 'Adjacent tokens'
    comments=0
    call file%visit_comments(visit)
    if (comments/=4) error stop 'Missing physical comments'
    call check_search()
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
    call check_outline()
contains
    subroutine check_outline()
        type(source_outline) :: tree
        type(outline_entry) :: node,saved
        type(token) :: word
        type(liminal) :: gap
        integer :: j
        integer, parameter :: parents(*)=[0,1,1,1,4,1,6,0]

        call check('empty.f90','! only')
        call file%outline(tree)
        if (tree%count()/=0) error stop 'Invented scope'
        call check('structure.F90','module M'//crlf//'type :: State; end type'//crlf// &
            'interface operator ( + ); end interface'//crlf// &
            'abstract interface; subroutine S; end; end interface'//crlf// &
            'contains'//crlf//'!> Compute'//crlf//'pure real &'//crlf//'  function F(x)'//crlf// &
            'block; type :: Local; end type; end block'//crlf//'end function; end module'//crlf// &
            '#if 0'//crlf//'module Hidden; end module'//crlf//'#endif'//crlf//'subroutine unfinished')
        call file%outline(tree)
        if (tree%count()/=size(parents)) error stop 'Full outline'
        do j=1,tree%count()
            node=tree%entry(j)
            if (node%parent()/=parents(j)) error stop 'Outline parent'
        end do
        if (node%closing_statement()/=0) error stop 'Invented closing statement'
        node=tree%entry(3)
        if (node%kind()/='interface'.or.node%name()/='operator(+)') error stop 'Generic name'
        if (node%is_last_child().or.node%is_abstract()) error stop 'Sibling or abstract classification'
        node=tree%entry(4)
        if (.not.node%is_abstract().or.len(node%name())/=0) error stop 'Abstract interface'
        saved=tree%entry(6)
        if (saved%opening_statement()/=11.or.saved%closing_statement()/=16) error stop 'Function extent'
        if (.not.saved%is_last_child().or.saved%line()/=7) error stop 'Prefixed function'
        word=saved%first_token()
        gap=word%before()
        if (.not.word%matches('pure').or.index(gap%text(),'!> Compute')==0) error stop 'Outline to liminal'
        call file%outline(tree,units_only=.true.)
        if (tree%count()/=4.or.saved%name()/='F') error stop 'Rebuilding outline invalidated entry'
        node=tree%entry(3)
        if (node%text()/='function F'.or.node%line()/=8.or.node%column()/=3) error stop 'Unit keyword'
        if (node%parent()/=1.or.node%opening_statement()/=11) error stop 'Unit parent'

        call check('main.f','      INTERFACE'//nl//'      END INTERFACE'//nl//'      END')
        call file%outline(tree)
        if (tree%count()/=2) error stop 'Headerless program'
        node=tree%entry(1)
        if (.not.node%is_implicit().or.len(node%text())/=0.or.node%closing_statement()/=3) error stop 'Implicit header'
        node=tree%entry(2)
        if (node%parent()/=1.or.node%opening_statement()/=1.or.node%is_abstract()) error stop 'First scope'
    end subroutine

    subroutine check_search()
        type(name_search) :: search
        type(name_match) :: hit,prior
        character(*), parameter :: chain='A % a % &'//crlf//'  A'
        call search%compile('a%%b',ok)
        if (ok) error stop 'Empty component accepted'
        call search%compile('a%',ok)
        if (ok) error stop 'Trailing percent accepted'
        call search%compile(' a % A ',ok)
        if (.not.ok) error stop 'Component query'
        call check('names.f90',chain//'; a; %a'//achar(13)//"print *, 'a%a' ! a%a")
        if (file%line_count()/=3.or.file%line_text(2)/='  A; a; %a') error stop 'Mixed endings'
        call search%start(file)
        if (.not.search%next(prior)) error stop 'First hit'
        if (.not.search%next(hit)) error stop 'Overlapping hit'
        if (prior%text()/='A % a'.or.prior%spelling()/='A%a') error stop 'Lost previous hit'
        if (hit%text()/=chain(5:).or.hit%spelling()/='a%A') error stop 'Continued chain'
        if (hit%component_count()/=2) error stop 'Component count'
        t=hit%component(2)
        if (t%line()/=2.or.t%column()/=3.or..not.t%matches('a')) error stop 'Component token'
        if (search%next(hit)) error stop 'Crossed statement or matched string/comment'
        if (search%next(hit)) error stop 'Exhausted search restarted'
        call check('next.f','      a % A = 0')
        call search%start(file)
        if (.not.search%next(hit)) error stop 'Restart on fixed form'
        if (hit%column()/=7.or.hit%text()/='a % A') error stop 'Fixed component cover'
        t=file%token(2)
        if (t%is_name().or.t%matches('%')) error stop 'Matched punctuation'
        call check('unfinished.f90',"x = 'unfinished"//crlf//'y = 2'//nl)
        if (file%line_count()/=2.or.file%line_text(2)/='y = 2') error stop 'Physical lines in partial input'
    end subroutine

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
