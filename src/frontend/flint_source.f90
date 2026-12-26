! Direct inquiries over one unexpanded file. Handles borrow the owner;
! keep it TARGET and do not reload it while using any of its handles.
module flint_source
    use flint_lexical, only: lexical_form, describe_token
    use iso_fortran_env, only: int8
    use bulk_scanner, only: kind_names, inactive_bit, comment, lower, matches_key
    use frontend, only: file_data => source_file, analysis_request, analyze_file, analyze_buffer, logical_tokens, token_view
    use preprocessing, only: options, string
    use conditions, only: identifier
    use semantic_views, only: name_hash
    use syntax, only: classify, statement
    use index_statistics, only: metrics, measure
    use flint_statements, only: stmt_block, stmt_interface, stmt_label, stmt_program
    implicit none
    private
    public :: source_file, token, liminal, source_fragment, options
    public :: name_search, name_match
    public :: source_outline, outline_entry
    public :: metrics, index_file, line_map, lower
    public :: lexical_form

    type line_map
        private
        integer, allocatable :: starts(:)
    contains
        procedure :: build => build_lines
        procedure :: locate
    end type

    ! Keep the sparse program-unit table produced from the scanner events.
    ! The larger statement table is only needed for a full outline.
    type(analysis_request), parameter :: source_request=analysis_request(physical_units=.true.)

    type source_file
        private
        type(file_data) :: data
        integer, allocatable :: starts(:)
    contains
        procedure :: load
        procedure :: load_string
        procedure :: line_count
        procedure :: line_text
        procedure :: statement_count
        procedure :: statistics
        procedure :: outline => build_outline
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
        procedure :: lexical
        procedure :: is_name
        procedure :: matches
        procedure :: before
        procedure :: after
    end type

    ! Compile once, then restart the cursor for each file. A match borrows
    ! only the file, so advancing the cursor does not invalidate it.
    type name_search
        private
        type(string), allocatable :: parts(:)
        integer :: key, statement, position
        type(source_file), pointer :: file=>null()
    contains
        procedure :: compile
        procedure :: start
        procedure :: next
    end type

    type, extends(source_span) :: name_match
        private
        integer :: first,last
    contains
        procedure :: spelling => match_spelling
        procedure :: component_count
        procedure :: component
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

    type, extends(source_span) :: outline_entry
        private
        integer :: category
        integer :: owner=0,opening=0,closing=0,name_first=0,name_last=0
        logical :: implicit_main=.false.,abstract_interface=.false.,last_child=.true.
    contains
        procedure :: kind => entry_kind
        procedure :: name => entry_name
        procedure :: parent => entry_parent
        procedure :: opening_statement
        procedure :: closing_statement
        procedure :: first_token
        procedure :: is_implicit
        procedure :: is_abstract
        procedure :: is_last_child
    end type

    type source_outline
        private
        type(outline_entry), allocatable :: entries(:)
    contains
        procedure :: count => entry_count
        procedure :: entry
    end type
contains
    subroutine load(self,path,ok,config)
        class(source_file), intent(out) :: self
        character(*), intent(in) :: path
        logical, intent(out) :: ok
        type(options), optional, intent(in) :: config
        call scan_source(path, self%data, ok, config)
        if (ok) call index_lines(self%data%text,self%starts)
    end subroutine

    ! Statistics-only callers skip the per-line lookup table.
    subroutine scan_source(path, data, ok, config)
        character(*), intent(in) :: path
        type(file_data), intent(out) :: data
        logical, intent(out) :: ok
        type(options), optional, intent(in) :: config
        if (present(config)) then
            call analyze_file(path, config, source_request, data, ok)
        else
            call analyze_file(path, options(), source_request, data, ok)
        end if
    end subroutine scan_source

    integer function line_count(self)
        class(source_file), intent(in) :: self
        line_count=0
        if (.not.allocated(self%starts)) return
        line_count=size(self%starts)
        if (self%starts(line_count)==size(self%data%text)) line_count=line_count-1
    end function

    function line_text(self,i) result(value)
        class(source_file), intent(in) :: self
        integer, intent(in) :: i
        character(:), allocatable :: value
        integer :: a,b
        if (i<1.or.i>self%line_count()) error stop 'flint_source: line index out of range'
        a=self%starts(i)
        b=size(self%data%text)
        if (i<size(self%starts)) then
            b=self%starts(i+1)-1
            if (b>a) then
                if (self%data%text(b)==achar(13)) b=b-1
            end if
        end if
        value=transfer(self%data%text(a+1:b),repeat(' ',b-a))
    end function

    subroutine load_string(self,path,bytes,ok,config)
        class(source_file), intent(out) :: self
        character(*), intent(in) :: path,bytes
        logical, intent(out) :: ok
        type(options), optional, intent(in) :: config
        self%data%text=transfer(bytes,' ',len(bytes))
        if (present(config)) then
            call analyze_buffer(path,config,source_request,self%data,ok)
        else
            call analyze_buffer(path,options(),source_request,self%data,ok)
        end if
        if (ok) call index_lines(self%data%text,self%starts)
    end subroutine

    subroutine index_lines(raw,starts)
        character, intent(in) :: raw(:)
        integer, allocatable, intent(out) :: starts(:)
        integer :: i,j
        ! Even an incomplete string can absorb its record terminator.
        ! Source locations must remain independent of tokenization.
        allocate(starts(1+count(raw==achar(10).or.raw==achar(13))))
        j=1
        starts(j)=0
        do i=1,size(raw)
            if (raw(i)/=achar(10).and.raw(i)/=achar(13)) cycle
            if (raw(i)==achar(13).and.i<size(raw)) then
                if (raw(i+1)==achar(10)) cycle
            end if
            j=j+1
            starts(j)=i
        end do
        if (j<size(starts)) starts=starts(:j)
    end subroutine

    subroutine build_lines(self,raw)
        class(line_map), intent(out) :: self
        character, intent(in) :: raw(:)
        call index_lines(raw,self%starts)
    end subroutine

    subroutine locate(self,offset,row,col)
        class(line_map), intent(in) :: self
        integer, intent(in) :: offset
        integer, intent(out) :: row,col
        if (offset<0) error stop 'flint_source: negative byte offset'
        row=through(self%starts,offset)
        col=offset-self%starts(row)+1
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

    subroutine lexical(self,form,label)
        class(token), intent(in) :: self
        type(lexical_form), intent(out) :: form
        logical, optional, intent(in) :: label
        type(token_view) :: v
        call logical_tokens(self%file%data%text,self%file%data%index,v)
        call describe_token(v%text,v%lo,v%hi,v%stmt,self%index,form,label)
    end subroutine

    function before(self) result(g)
        class(token), intent(in) :: self
        type(liminal) :: g
        g=self%file%gap(self%index-1)
    end function

    logical function is_name(self)
        class(token), intent(in) :: self
        is_name=self%file%data%index%hash(self%index)/=0
    end function

    logical function matches(self,name)
        class(token), intent(in) :: self
        character(*), intent(in) :: name
        type(token_view) :: v
        matches=self%is_name()
        if (.not.matches) return
        call logical_tokens(self%file%data%text,self%file%data%index,v)
        matches=matches_key(v%text,v%lo(self%index),v%hi(self%index),lower(trim(name)))
    end function

    subroutine compile(self,pattern,ok)
        class(name_search), intent(out) :: self
        character(*), intent(in) :: pattern
        logical, intent(out) :: ok
        integer :: i,n,a,b
        n=1
        do i=1,len(pattern)
            if (pattern(i:i)=='%') n=n+1
        end do
        allocate(self%parts(n))
        a=1
        ok=.false.
        do i=1,n
            b=index(pattern(a:),'%')+a-2
            if (i==n) b=len(pattern)
            associate(part=>self%parts(i))
                part%value=lower(trim(adjustl(pattern(a:b))))
                if (len(part%value)==0.or.identifier(part%value)/=len(part%value)) then
                    deallocate(self%parts)
                    return
                end if
            end associate
            a=b+2
        end do
        self%key=name_hash(self%parts(1)%value)
        ok=.true.
    end subroutine

    subroutine start(self,file)
        class(name_search), intent(inout) :: self
        type(source_file), target, intent(in) :: file
        if (.not.allocated(self%parts)) error stop 'flint_source: compile a valid name first'
        self%file=>file
        self%statement=1
        self%position=1
    end subroutine

    logical function next(self,hit) result(found)
        class(name_search), intent(inout) :: self
        type(name_match), intent(out) :: hit
        type(token_view) :: v
        integer :: i,j,k,width,last
        if (.not.associated(self%file)) error stop 'flint_source: start the search first'
        found=.false.
        call logical_tokens(self%file%data%text,self%file%data%index,v)
        width=2*size(self%parts)-1
        do while(self%statement<size(v%stmt))
            last=v%stmt(self%statement+1)
            candidates: do i=self%position,last-width+1
                if (v%hash(i)/=self%key) cycle
                do k=1,size(self%parts)
                    j=i+2*(k-1)
                    if (k>1) then
                        if (v%hash(j)==0) cycle candidates
                        if (.not.matches_key(v%text,v%lo(j-1),v%hi(j-1),'%')) cycle candidates
                    end if
                    if (.not.matches_key(v%text,v%lo(j),v%hi(j),self%parts(k)%value)) cycle candidates
                end do
                hit%file=>self%file
                hit%first=i
                hit%last=i+width-1
                hit%left=v%source_lo(i)
                hit%right=v%source_hi(hit%last)
                self%position=i+1
                found=.true.
                return
            end do candidates
            self%statement=self%statement+1
            self%position=last+1
        end do
    end function

    integer function component_count(self)
        class(name_match), intent(in) :: self
        component_count=(self%last-self%first)/2+1
    end function

    function component(self,i) result(t)
        class(name_match), intent(in) :: self
        integer, intent(in) :: i
        type(token) :: t
        if (i<1.or.i>self%component_count()) error stop 'flint_source: component index out of range'
        t=self%file%token(self%first+2*(i-1))
    end function

    function match_spelling(self) result(value)
        class(name_match), intent(in) :: self
        character(:), allocatable :: value
        call join_tokens(self%file,self%first,self%last,value)
    end function

    ! Component chains and generic interface names can span multiple
    ! tokens. Keep original case, omitting the intervening liminals.
    subroutine join_tokens(file,first,last,value)
        class(source_file), target, intent(in) :: file
        integer, intent(in) :: first,last
        character(:), allocatable, intent(out) :: value
        type(token_view) :: v
        integer :: j,n,p
        call logical_tokens(file%data%text,file%data%index,v)
        n=sum(v%hi(first:last)-v%lo(first:last))
        allocate(character(n) :: value)
        p=0
        do j=first,last
            n=v%hi(j)-v%lo(j)
            value(p+1:p+n)=transfer(v%text(v%lo(j)+1:v%hi(j)),repeat(' ',n))
            p=p+n
        end do
    end subroutine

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

    ! Bulk indexing needs no random line access, so omit the line table.
    subroutine index_file(path,stats,ok,config,extended)
        character(*), intent(in) :: path
        type(metrics), intent(out) :: stats
        logical, intent(out) :: ok
        type(options), optional, intent(in) :: config
        logical, optional, intent(in) :: extended
        type(source_file) :: file
        call scan_source(path, file%data, ok, config)
        if (ok) call file%statistics(stats,extended)
    end subroutine

    subroutine statistics(self,stats,extended)
        class(source_file), target, intent(in) :: self
        type(metrics), intent(out) :: stats
        logical, optional, intent(in) :: extended
        type(token_view) :: v
        logical :: full
        full=.false.
        if (present(extended)) full=extended
        call logical_tokens(self%data%text,self%data%index,v)
        associate(idx=>self%data%index)
            call measure(stats,v%text,idx%kinds(:idx%lexemes),v%lo,v%hi,v%hash,v%stmt,v%units,full,self%data%text)
        end associate
    end subroutine

    subroutine build_outline(self,tree,units_only)
        class(source_file), target, intent(in) :: self
        type(source_outline), intent(out) :: tree
        logical, optional, intent(in) :: units_only
        type(token_view) :: v
        type(statement), allocatable :: items(:)
        integer, allocatable :: position(:),last_child(:)
        integer :: s,p,i,n,total,ns
        logical :: sparse

        sparse=.false.
        if (present(units_only)) sparse=units_only
        call logical_tokens(self%data%text,self%data%index,v)
        ns=size(v%stmt)-1
        n=0
        if (sparse) then
            total=size(v%units)
            allocate(tree%entries(total),last_child(0:total))
            last_child=0
            do i=1,total
                associate(u=>v%units(i))
                    call add(u%kind,u%parent,u%first,u%closing,u%keyword,u%name)
                end associate
            end do
            return
        end if

        call classify(v%text,v%lo,v%hi,v%hash,v%stmt,v%units,items)
        ! Headerless programs occupy extra scope slots. Emit each just
        ! before its first statement, which may itself open an interface.
        total = ubound(items, 1) - ns + count(items(1:ns)%name /= 0 .or. items(1:ns)%kind == stmt_interface)
        allocate(tree%entries(total),last_child(0:total),position(0:ubound(items,1)))
        last_child=0
        position=0
        do s=1,ns
            p=items(s)%scope
            if (p>ns.and.position(p)==0) then
                call add(stmt_program,0,s,items(p)%closing,0,0)
                position(p)=n
            end if
            if (items(s)%name == 0 .and. items(s)%kind /= stmt_interface) cycle
            ! Anonymous blocks are scopes, but have no outline entry.
            do while(items(p)%kind == stmt_block)
                p=items(p)%scope
            end do
            call add(items(s)%kind, position(p), s, items(s)%closing, items(s)%code, items(s)%name)
            position(s)=n
        end do
    contains
        subroutine add(category,parent,opening,closing,code,name)
            integer, intent(in) :: category
            integer, intent(in) :: parent,opening,closing,code,name
            integer :: previous
            n=n+1
            previous=last_child(parent)
            if (previous>0) tree%entries(previous)%last_child=.false.
            last_child(parent)=n
            associate(node=>tree%entries(n))
                node%file=>self
                node%category=category
                node%owner=parent
                node%opening=opening
                node%closing=closing
                node%name_first=name
                node%name_last=name
                node%implicit_main=code==0
                if (code==0) then
                    node%left=v%source_lo(v%stmt(opening)+1)
                    node%right=node%left
                    return
                end if
                node%left=v%source_lo(code)
                if (category==stmt_interface) then
                    node%abstract_interface=matches_key(v%text,v%lo(code),v%hi(code),'abstract')
                    node%name_last=v%stmt(opening+1)
                end if
                node%right=v%source_hi(node%name_last)
            end associate
        end subroutine
    end subroutine

    integer function entry_count(self)
        class(source_outline), intent(in) :: self
        entry_count=size(self%entries)
    end function

    function entry(self,i) result(node)
        class(source_outline), intent(in) :: self
        integer, intent(in) :: i
        type(outline_entry) :: node
        if (i<1.or.i>self%count()) error stop 'flint_source: outline index out of range'
        node=self%entries(i)
    end function

    function entry_kind(self) result(category)
        class(outline_entry), intent(in) :: self
        character(16) :: category
        category=stmt_label(self%category)
    end function

    function entry_name(self) result(value)
        class(outline_entry), intent(in) :: self
        character(:), allocatable :: value
        if (self%name_first==0) then
            value=''
        else
            call join_tokens(self%file,self%name_first,self%name_last,value)
        end if
    end function

    integer function entry_parent(self)
        class(outline_entry), intent(in) :: self
        entry_parent=self%owner
    end function

    integer function opening_statement(self)
        class(outline_entry), intent(in) :: self
        opening_statement=self%opening
    end function

    integer function closing_statement(self)
        class(outline_entry), intent(in) :: self
        closing_statement=self%closing
    end function

    function first_token(self) result(t)
        class(outline_entry), intent(in) :: self
        type(token) :: t
        t=self%file%token(self%file%data%index%stmt(self%opening)+1)
    end function

    logical function is_implicit(self)
        class(outline_entry), intent(in) :: self
        is_implicit=self%implicit_main
    end function

    logical function is_abstract(self)
        class(outline_entry), intent(in) :: self
        is_abstract=self%abstract_interface
    end function

    logical function is_last_child(self)
        class(outline_entry), intent(in) :: self
        is_last_child=self%last_child
    end function
end module
