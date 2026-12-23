! Direct inquiries over one unexpanded file. Handles borrow the owner;
! keep it TARGET and do not reload it while using any of its handles.
module flint_source
    use iso_fortran_env, only: int8
    use bulk_scanner, only: kind_names, inactive_bit, newline, comment
    use frontend, only: file_data => source_file, analysis_request, analyze_file, analyze_buffer
    use preprocessing, only: options
    implicit none
    private
    public :: source_file, token, liminal, source_fragment, options

    type source_file
        private
        type(file_data) :: data
        integer, allocatable :: starts(:)
    contains
        procedure :: load
        procedure :: load_string
        procedure :: statement_count
        procedure :: unit_header_count
        procedure :: token_fragment_count
        procedure :: token_count
        procedure :: token => get_token
        procedure :: gap
        procedure :: fragment_count
        procedure :: fragment => get_fragment
        procedure :: visit_comments
    end type

    type source_span
        private
        class(source_file), pointer :: file=>null()
        integer :: left=0, right=0
    contains
        procedure :: text
        procedure :: line
        procedure :: column
        procedure :: offsets
    end type

    type, extends(source_span) :: token
        private
        integer :: index
    contains
        procedure :: spelling
        procedure :: before
        procedure :: after
    end type

    type, extends(source_span) :: liminal
        private
        integer :: first,last
    contains
        procedure :: count => gap_count
        procedure :: fragment => gap_fragment
    end type

    type, extends(source_span) :: source_fragment
        private
        integer(int8) :: code
    contains
        procedure :: kind
        procedure :: is_comment
        procedure :: inactive
    end type
contains
    subroutine load(self,path,ok,config)
        class(source_file), intent(out) :: self
        character(*), intent(in) :: path
        logical, intent(out) :: ok
        type(options), optional, intent(in) :: config
        if (present(config)) then
            call analyze_file(path,config,analysis_request(),self%data,ok)
        else
            call analyze_file(path,options(),analysis_request(),self%data,ok)
        end if
        if (ok) call index_lines(self)
    end subroutine

    subroutine load_string(self,path,bytes,ok,config)
        class(source_file), intent(out) :: self
        character(*), intent(in) :: path,bytes
        logical, intent(out) :: ok
        type(options), optional, intent(in) :: config
        self%data%text=transfer(bytes,' ',len(bytes))
        if (present(config)) then
            call analyze_buffer(path,config,analysis_request(),self%data,ok)
        else
            call analyze_buffer(path,options(),analysis_request(),self%data,ok)
        end if
        if (ok) call index_lines(self)
    end subroutine

    subroutine index_lines(self)
        class(source_file), intent(inout) :: self
        integer :: i,j
        associate(idx=>self%data%index)
            allocate(self%starts(1+count(iand(idx%kinds(:idx%lexemes),inactive_bit-1_int8)==newline)))
            j=1
            self%starts(j)=0
            do i=1,idx%lexemes
                if (iand(idx%kinds(i),inactive_bit-1_int8)/=newline) cycle
                j=j+1
                self%starts(j)=idx%ends(i)
            end do
        end associate
    end subroutine

    ! Number of entries <= offset in a sorted vector.
    integer function through(values,offset) result(n)
        integer, intent(in) :: values(:),offset
        integer :: high,mid
        n=0
        high=size(values)
        do while(n<high)
            mid=n+(high-n+1)/2
            if (values(mid)<=offset) then
                n=mid
            else
                high=mid-1
            end if
        end do
    end function

    integer function line(self)
        class(source_span), intent(in) :: self
        line=through(self%file%starts,self%left)
    end function

    integer function column(self)
        class(source_span), intent(in) :: self
        column=1+self%left-self%file%starts(self%line())
    end function

    function offsets(self)
        class(source_span), intent(in) :: self
        integer :: offsets(2)
        offsets=[self%left,self%right]
    end function

    function text(self) result(value)
        class(source_span), intent(in) :: self
        character(:), allocatable :: value
        value=transfer(self%file%data%text(self%left+1:self%right),repeat(' ',self%right-self%left))
    end function

    integer function token_count(self)
        class(source_file), intent(in) :: self
        token_count=0
        if (.not.allocated(self%starts)) return
        associate(idx=>self%data%index)
            token_count=idx%stmt(idx%statements+1)
        end associate
    end function

    integer function statement_count(self)
        class(source_file), intent(in) :: self
        statement_count=self%data%index%statements
    end function

    integer function unit_header_count(self)
        class(source_file), intent(in) :: self
        unit_header_count=self%data%index%unit_headers
    end function

    integer function token_fragment_count(self)
        class(source_file), intent(in) :: self
        token_fragment_count=self%data%index%tokens
    end function

    function get_token(self,i) result(t)
        class(source_file), target, intent(in) :: self
        integer, intent(in) :: i
        type(token) :: t
        if (i<1.or.i>self%token_count()) error stop 'flint_source: token index out of range'
        t%file=>self
        t%index=i
        associate(idx=>self%data%index)
            t%left=idx%lo(i)
            t%right=idx%hi(i)
            if (allocated(idx%joined%source_lo)) t%left=idx%joined%source_lo(i)
            if (allocated(idx%joined%source_hi)) t%right=idx%joined%source_hi(i)
        end associate
    end function

    function spelling(self) result(value)
        class(token), intent(in) :: self
        character(:), allocatable :: value
        integer :: a,b
        associate(idx=>self%file%data%index)
            if (allocated(idx%joined%text)) then
                a=idx%lo(self%index)
                b=idx%hi(self%index)
                value=transfer(idx%joined%text(a+1:b),repeat(' ',b-a))
            else
                value=self%text()
            end if
        end associate
    end function

    function before(self) result(g)
        class(token), intent(in) :: self
        type(liminal) :: g
        g=self%file%gap(self%index-1)
    end function

    function after(self) result(g)
        class(token), intent(in) :: self
        type(liminal) :: g
        g=self%file%gap(self%index)
    end function

    ! The physical cover of a continued token can itself contain comments.
    ! Only material outside both covers belongs to their shared gap.
    function gap(self,i) result(g)
        class(source_file), target, intent(in) :: self
        integer, intent(in) :: i
        type(liminal) :: g
        type(token) :: t
        integer :: n
        n=self%token_count()
        if (i<0.or.i>n) error stop 'flint_source: gap index out of range'
        g%file=>self
        g%left=0
        g%right=size(self%data%text)
        if (i>0) then
            t=self%token(i)
            g%left=t%right
        end if
        if (i<n) then
            t=self%token(i+1)
            g%right=t%left
        end if
        associate(ends=>self%data%index%ends(:self%data%index%lexemes))
            g%first=through(ends,g%left)+1
            g%last=through(ends,g%right)
        end associate
    end function

    integer function gap_count(self)
        class(liminal), intent(in) :: self
        gap_count=self%last-self%first+1
    end function

    function gap_fragment(self,i) result(part)
        class(liminal), intent(in) :: self
        integer, intent(in) :: i
        type(source_fragment) :: part
        if (i<1.or.i>self%count()) error stop 'flint_source: gap fragment out of range'
        part=self%file%fragment(self%first+i-1)
    end function

    integer function fragment_count(self)
        class(source_file), intent(in) :: self
        fragment_count=self%data%index%lexemes
    end function

    function get_fragment(self,i) result(part)
        class(source_file), target, intent(in) :: self
        integer, intent(in) :: i
        type(source_fragment) :: part
        if (i<1.or.i>self%fragment_count()) error stop 'flint_source: fragment index out of range'
        part%file=>self
        associate(idx=>self%data%index)
            if (i>1) part%left=idx%ends(i-1)
            part%right=idx%ends(i)
            part%code=idx%kinds(i)
        end associate
    end function

    function kind(self) result(name)
        class(source_fragment), intent(in) :: self
        character(12) :: name
        name=kind_names(iand(self%code,inactive_bit-1_int8))
    end function

    logical function is_comment(self)
        class(source_fragment), intent(in) :: self
        is_comment=iand(self%code,inactive_bit-1_int8)==comment
    end function

    logical function inactive(self)
        class(source_fragment), intent(in) :: self
        inactive=self%code>=inactive_bit
    end function

    subroutine visit_comments(self,visit)
        class(source_file), target, intent(in) :: self
        interface
            subroutine visit(part)
                import source_fragment
                type(source_fragment), intent(in) :: part
            end subroutine
        end interface
        integer :: i
        do i=1,self%fragment_count()
            if (iand(self%data%index%kinds(i),inactive_bit-1_int8)==comment) call visit(self%fragment(i))
        end do
    end subroutine
end module
