! Source-independent documentation records. Indices into units are local to
! one source file; slot zero represents the external program-unit group.
module documentation
    use iso_fortran_env, only: int8
    use bulk_scanner, only: comment, newline, inactive_bit
    use preprocessing, only: string, macro_history, macro_table
    use expansion, only: semantic_source
    use frontend, only: source_index, index_buffer
    use paths, only: lower
    use syntax
    use symbols, only: argument_lists, entity_role, component_role, parameter_role, dummy_role, procedure_role, local_names
    use symbols, only: entity_ref, declared_entity
    use declarations, only: spelling,group_end,span
    implicit none
    private
    public :: document, unit_doc, extract, check_docs, names, visible
    character(*), parameter :: lf=achar(10)

    type names
        type(string), allocatable :: list(:)
        integer :: n=0
    contains
        procedure :: add, has
    end type
    type variable
        character(:), allocatable :: name, description, intent, origin
        character(16) :: category
        integer :: line
        integer :: role=0
        logical :: documented, is_pointer=.false.
    end type
    type unit_doc
        character(:), allocatable :: name, qualified, signature, summary, footer
        character(:), allocatable :: host
        character(16) :: kind
        integer :: parent=0, line=0, count=0
        logical :: documented=.false., abstract=.false., default_public=.true., body=.false.
        type(variable), allocatable :: vars(:)
        type(names) :: args, exports, hidden, specifics, calls, uses, imports, called_keys
    end type
    type document
        type(unit_doc), allocatable :: units(:)
    end type
    type remark
        integer :: gap,line,after_line
        character(:), allocatable :: raw
    end type
contains
    logical function has(self,name)
        class(names), intent(in) :: self
        character(*), intent(in) :: name
        integer :: i
        has=.true.
        do i=1,self%n
            if (self%list(i)%value == name) return
        end do
        has=.false.
    end function

    subroutine add(self,name)
        class(names), intent(inout) :: self
        character(*), intent(in) :: name
        type(string), allocatable :: more(:)
        if (self%has(name)) return
        if (.not.allocated(self%list)) allocate(self%list(4))
        if (size(self%list)==self%n) then
            allocate(more(2*self%n))
            more(:self%n)=self%list
            call move_alloc(more,self%list)
        end if
        self%n=self%n+1
        self%list(self%n)%value=name
    end subroutine

    logical function visible(unit,key)
        type(unit_doc), intent(in) :: unit
        character(*), intent(in) :: key
        visible=unit%exports%has(key).or.(unit%default_public.and..not.unit%hidden%has(key))
    end function

    recursive subroutine extract(view,history,ends,kinds,doc,ok)
        type(semantic_source), target, intent(in) :: view
        integer, intent(in) :: ends(:)
        type(macro_history), intent(in) :: history
        integer(int8), intent(in) :: kinds(:)
        type(document), intent(out) :: doc
        logical, intent(out) :: ok
        character, contiguous, pointer :: text(:)
        integer, contiguous, pointer :: lo(:),hi(:),hash(:),stmt(:)
        type(statement), allocatable :: st(:)
        type(local_names) :: locals
        type(entity_ref) :: ref
        type(span), allocatable :: args(:)
        type(remark), allocatable :: notes(:)
        integer, allocatable :: lines(:),before(:),owner(:),capacity(:)
        integer :: i,j,k,t,n,s,u,p,a,b,l,r,nt,line,offset,first,last,closing,site,after_line
        character(:), allocatable :: group,key,word,previous
        logical :: binding

        text=>view%text
        lo=>view%lo
        hi=>view%hi
        hash=>view%hash
        stmt=>view%stmt
        call classify(text,lo,hi,hash,stmt,view%units,st)
        call argument_lists(text,lo,hi,stmt,st,args)
        call locals%build(st,hash)
        nt=stmt(size(stmt))
        allocate(lines(0:nt),before(0:nt+1),notes(count(kinds==comment)))
        ! before(t) counts comments before token t. Gap t is shared by
        ! the tail of t and the head of t+1, including the file boundaries.
        n=0
        t=0
        line=1
        offset=0
        site=1
        after_line=0
        before(0)=0
        lines(0)=0
        do i=1,size(ends)
            ! Generated tokens share the location of their source invocation.
            do while(t<nt)
                if (view%source_lo(t+1)>=ends(i)) exit
                t=t+1
                lines(t)=line
                before(t)=n
            end do
            if (t>0) then
                if (view%source_hi(t)==ends(i)) after_line=line
            end if
            if (kinds(i)==comment) then
                ! A comment inside a split token is not an outer remark.
                if (t>0) then
                    if (view%source_hi(t)>offset) then
                        offset=ends(i)
                        cycle
                    end if
                end if
                ! Internal comments remain in the physical invocation. Only
                ! its outer gaps supply documentation for generated entities.
                do while(site<=view%count)
                    if (view%expansions(site)%right>offset) exit
                    site=site+1
                end do
                if (site<=view%count) then
                    if (view%expansions(site)%left<=offset) then
                        offset=ends(i)
                        cycle
                    end if
                end if
                n=n+1
                notes(n)%gap=t
                notes(n)%line=line
                notes(n)%after_line=after_line
                notes(n)%raw=bytes(offset,ends(i))
            end if
            if (iand(kinds(i),inactive_bit-1_int8)==newline) line=line+1
            offset=ends(i)
        end do
        before(nt+1)=n
        ok=.false.
        allocate(owner(0:ubound(st,1)),capacity(0:size(stmt)-1))
        owner=0
        capacity=0
        n=0
        do s=1,size(stmt)-1
            p=owner(st(s)%scope)
            if (st(s)%kind=='block') then
                ! Calls still belong to the enclosing procedure. Block
                ! declarations and imports do not belong to its API.
                owner(s)=p
            else if (st(s)%name>0.or.st(s)%kind=='interface') then
                if (st(s)%closing==0) return
                n=n+1
                owner(s)=n
            else if (allocated(st(s)%decl%entities)) then
                capacity(p)=capacity(p)+size(st(s)%decl%entities)
            else if (st(s)%tag=='d') then
                capacity(p)=capacity(p)+stmt(s+1)-stmt(s)
            end if
        end do
        allocate(doc%units(0:n))
        do i=0,n
            allocate(doc%units(i)%vars(capacity(i)))
        end do
        doc%units(0)%qualified=''
        doc%units(0)%name='External'
        doc%units(0)%kind='external'
        group=''
        do s=1,size(stmt)-1
            p=owner(st(s)%scope)
            first=stmt(s)+1
            last=stmt(s+1)
            a=st(s)%code
            if (a>last) cycle
            l=before(first-1)+1
            r=before(first)
            if (st(s)%kind=='block') cycle
            if (st(st(s)%scope)%kind=='block') then
                if (st(s)%kind=='declaration'.or.st(s)%kind=='use') cycle
            end if
            if (owner(s)>0) then
                group=''
                u=owner(s)
                closing=stmt(st(s)%closing)
                associate(d=>doc%units(u))
                    d%parent=p
                    d%kind=st(s)%kind
                    d%line=lines(first)
                    d%name=''
                    b=st(s)%name
                    if (b>0) d%name=token(b)
                    if (d%kind=='submodule') then
                        d%host=lower(token(a+2))
                        d%name=token(a+2)//'@'//d%name
                        if (last==a+6) d%host=d%host//'@'//lower(token(a+4))
                    end if
                    d%abstract=spelling(text,lo,hi,a)=='abstract'
                    if (d%kind=='type') then
                        do j=a+1,b-1
                            if (spelling(text,lo,hi,j)=='abstract') d%abstract=.true.
                        end do
                    end if
                    if (d%kind=='interface'.and.b>0) then
                        do j=b+1,last
                            d%name=d%name//token(j)
                        end do
                    end if
                    if (doc%units(p)%kind=='interface') then
                        d%body=.true.
                        d%abstract=doc%units(p)%abstract
                        call doc%units(p)%specifics%add(lower(d%name))
                        d%parent=doc%units(p)%parent
                    end if
                    d%qualified=d%name
                    if (d%parent>0) d%qualified=doc%units(d%parent)%qualified//'::'//d%name
                    d%signature=''
                    previous=''
                    do j=first,last
                        word=token(j)
                        if (j>first.and.index(' ( ) [ ] , % = : ',' '//word//' ')==0.and. &
                            index(' ( [ % = : ',' '//previous//' ')==0) d%signature=d%signature//' '
                        d%signature=d%signature//word
                        previous=word
                    end do
                    if (args(s)%first>0) then
                        do j=args(s)%first,args(s)%last
                            if (hash(j)/=0) call d%args%add(lower(token(j)))
                        end do
                    end if
                    call strip(l,r,d%summary)
                    call strip(before(closing)+1,before(closing+1),d%footer)
                    d%documented=leading(l,r,.true.).or.leading(before(closing)+1,before(closing+1),.true.)
                    do j=r+1,before(last+1)
                        if (index(notes(j)%raw,'!>')==1.or.notes(j)%line>notes(j)%after_line+1) exit
                        if (marked(j)) d%documented=.true.
                    end do
                    if (d%kind=='interface') then
                        call strip(before(last)+1,before(last+1),word)
                        d%documented=len_trim(d%summary//word)>0
                    end if
                end associate
                cycle
            end if
            associate(d=>doc%units(p))
                select case(st(s)%kind)
                case ('public','private')
                    if (a==last) d%default_public=st(s)%kind=='public'
                    do j=a+1,last
                        if (hash(j)==0) cycle
                        if (st(s)%kind=='public') then
                            call d%exports%add(lower(token(j)))
                        else
                            call d%hidden%add(lower(token(j)))
                        end if
                    end do
                case ('use')
                    j=a+1
                    do k=j,last
                        if (spelling(text,lo,hi,k)=='intrinsic') exit
                        if (token(k)=='::') j=k+1
                    end do
                    if (k<=last) cycle
                    if (j>last) cycle
                    key=lower(token(j))
                    k=j+2
                    if (k<=last) then
                        if (spelling(text,lo,hi,k)=='only') then
                            k=k+2
                        else
                            call d%uses%add(key)
                        end if
                    else
                        call d%uses%add(key)
                    end if
                    do while(k<=last)
                        if (hash(k)/=0) then
                            word=lower(token(k))
                            if (k+2<=last) then
                                if (token(k+1)=='=>') k=k+2
                            end if
                            call d%imports%add(word//':'//key//':'//lower(token(k)))
                        end if
                        k=k+1
                    end do
                case ('declaration')
                    call variables(d)
                case ('procedure','generic','final')
                    binding=d%kind=='type'
                    if (.not.binding.and.d%kind/='interface') cycle
                    j=a+1
                    do k=j,last
                        if (token(k)=='::'.or.spelling(text,lo,hi,k)=='procedure') j=k+1
                    end do
                    do k=j,last
                        if (hash(k)==0) cycle
                        if (k>j) then
                            if (token(k-1)/=',') cycle
                        end if
                        if (binding) then
                            d%count=d%count+1
                            associate(v=>d%vars(d%count))
                                v%name=token(k)
                                v%category='binding'
                                if (st(s)%kind=='generic') v%category='generic-binding'
                                if (st(s)%kind=='final') v%category='final-binding'
                                v%line=lines(k)
                                v%description=''
                                v%intent=''
                                call strip(before(last)+1,before(last+1),word)
                                v%documented=leading(l,r,.false.).or.len_trim(word)>0
                            end associate
                            if (st(s)%kind=='generic') exit
                        else
                            call d%specifics%add(lower(token(k)))
                        end if
                    end do
                case default
                    if (index('EeC',st(s)%tag)==0) cycle
                    if (st(s)%kind=='format') cycle
                    word=spelling(text,lo,hi,a)
                    do j=a+1,last-1
                        if (hash(j)==0) cycle
                        if (text(lo(j+1)+1)/='(') cycle
                        if (text(lo(j-1)+1)=='%') cycle
                        ! BLOCK names disappear when calls are collected on
                        ! the enclosing procedure. Reject subscripts first.
                        if (st(st(s)%scope)%kind=='block') then
                            ref=locals%find(text,lo,hi,hash,j,st(s)%scope,host=.true.)
                            if (st(ref%scope)%kind=='block'.and..not.ref%callable) cycle
                        end if
                        key=lower(token(j))
                        if (keyword_group(j,key,word)) cycle
                        if (intrinsic_name(key).or.d%called_keys%has(key)) cycle
                        call d%called_keys%add(key)
                        call d%calls%add(token(j))
                    end do
                end select
            end associate
        end do
        do i=1,history%included
            associate(header=>history%includes(i))
                ! The first statement following the include has the same
                ! enclosing scope (including when it is the scope's END).
                do s=1,size(stmt)-1
                    if (stmt(s)==stmt(s+1)) cycle
                    if (view%source_lo(stmt(s)+1)>=header%offset) exit
                end do
                if (s>=size(stmt)) cycle
                if (st(st(s)%scope)%kind=='block') cycle
                p=owner(st(s)%scope)
                if (p==0) cycle
                call include_variables(header%path,header%text,header%mask,header%macros,doc%units(p),ok)
                if (.not.ok) return
            end associate
        end do
        ok=.true.
    contains
        function bytes(x,y) result(value)
            integer, intent(in) :: x,y
            character(y-x) :: value
            value=transfer(text(x+1:y),value)
        end function
        ! Only suppress keywords in their syntactic position. In particular,
        ! CALL write(x) and a nested function in an I/O list are real calls.
        logical function keyword_group(t,name,initial) result(keyword)
            integer, intent(in) :: t
            character(*), intent(in) :: name,initial
            integer :: h,action
            keyword=.false.
            select case(name)
            case ('if')
                keyword=initial=='else'.and.t==a+1
            case ('case','type')
                keyword=initial=='select'.and.t==a+1
            case ('is')
                keyword=(initial=='type'.or.initial=='class').and.t==a+1
            case ('while','concurrent')
                if (initial/='do') return
                do h=a+1,t-1
                    if (verify(token(h),'0123456789,')/=0) return
                end do
                keyword=.true.
            case default
                action=a
                if (initial=='if') action=group_end(text,lo,hi,a+1,last)+1
                if (action<1.or.action>last) return
                if (t==action) then
                    select case(name)
                    case ('read','write','open','close','inquire','backspace','rewind','endfile','flush','wait','allocate')
                        keyword=.true.
                    end select
                else if (t==action+2.and.spelling(text,lo,hi,action)=='allocate') then
                    h=group_end(text,lo,hi,t+1,last)
                    if (h>0.and.h<last) keyword=token(h+1)=='::'
                end if
            end select
        end function

        function token(idx) result(value)
            integer, intent(in) :: idx
            character(hi(idx)-lo(idx)) :: value
            value=bytes(lo(idx),hi(idx))
        end function
        logical function marked(idx)
            integer, intent(in) :: idx
            associate(raw=>notes(idx)%raw)
                marked=.false.
                if (len(raw)<3.or.index(raw,'!>@')==1) return
                marked=index('!<>',raw(2:2))>0.and.len_trim(raw(3:))>0
            end associate
        end function
        logical function leading(x,y,scope)
            integer, intent(in) :: x,y
            logical, intent(in) :: scope
            integer :: h,previous_line
            logical :: backward
            leading=.false.
            backward=.false.
            previous_line=0
            do h=x,y
                if (notes(h)%line>previous_line+1.or.index(notes(h)%raw,'!>')==1) backward=.false.
                previous_line=notes(h)%line
                if (index(notes(h)%raw,'!<')==1) backward=.true.
                if (backward) cycle
                if (index(notes(h)%raw,'!>')==1) leading=marked(h)
                if (index(notes(h)%raw,'!!')/=1.or..not.marked(h)) cycle
                if (scope.and.notes(h)%line>notes(h)%after_line) leading=.true.
            end do
        end function
        subroutine strip(x,y,value)
            integer, intent(in) :: x,y
            character(:), allocatable, intent(out) :: value
            integer :: h,m,prev
            value=''
            prev=0
            do h=x,y
                associate(raw=>notes(h)%raw)
                    if (len(raw)<2) cycle
                    if (index('!<>',raw(2:2))==0) cycle
                    if (prev>0) then
                        if (notes(h)%line>prev+1.and.len(value)>0) then
                            if (value(len(value):)/=lf) value=value//lf
                        end if
                        value=value//lf
                    end if
                    prev=notes(h)%line
                    m=3
                    if (index(raw(3:),' ')==1) m=4
                    value=value//raw(m:)
                end associate
            end do
        end subroutine
        subroutine variables(d)
            type(unit_doc), intent(inout) :: d
            integer :: h,q,x,y,z,base,start,finish
            logical :: shared
            character(:), allocatable :: intent,access
            associate(decl=>st(s)%decl)
                do h=l,r
                    if (index(notes(h)%raw,'!>@}')==1) group=''
                    if (index(notes(h)%raw,'!>@{')==1) then
                        call strip(h,r,group)
                        group=group(3:)
                        if (index(group,' ')==1) group=group(2:)
                    end if
                end do
                shared=leading(l,r,.false.).or.len_trim(group)>0
                intent=''
                access=''
                do h=1,size(decl%attributes)
                    x=decl%attributes(h)%first
                    select case(spelling(text,lo,hi,x))
                    case ('intent')
                        do q=x+2,decl%attributes(h)%last-1
                            intent=intent//token(q)
                        end do
                    case ('public','private')
                        access=lower(token(x))
                    end select
                end do
                base=d%count
                do h=1,size(decl%entities)
                    ref=declared_entity(st,s,h)
                    x=ref%name
                    y=min(last,decl%entities(h)%tokens%last+1)
                    d%count=d%count+1
                    associate(v=>d%vars(d%count))
                        v%name=token(x)
                        v%line=lines(x)
                        v%role=entity_role(text,lo,hi,hash,st,args,ref)
                        v%is_pointer=decl%is_pointer
                        v%intent=intent
                        call categorize(v,d%kind)
                        if (access=='public') call d%exports%add(lower(v%name))
                        if (access=='private') call d%hidden%add(lower(v%name))
                        start=before(x)+1
                        finish=before(y+1)
                        call strip(start,finish,v%description)
                        if (len(v%description)==0.or.index(v%description,'@{')>0.or.index(v%description,'@}')>0) &
                            v%description=group
                        v%documented=shared
                        do q=start,finish
                            z=notes(q)%gap
                            if (index(notes(q)%raw,'!>')==1.or.notes(q)%line>notes(q)%after_line+1) exit
                            if (.not.marked(q)) cycle
                            v%documented=.true.
                            if (z<decl%entities(h)%tokens%last) cycle
                            do x=base+1,d%count-1
                                if (d%vars(x)%line==lines(z).or.(z==last.and.notes(q)%line>notes(q)%after_line)) &
                                    d%vars(x)%documented=.true.
                            end do
                        end do
                    end associate
                end do
                ! The legacy renderer shares the last description. Presence
                ! checks above deliberately retain more precise ownership.
                do h=base+1,d%count-1
                    if (len(d%vars(h)%description)==0) d%vars(h)%description=d%vars(d%count)%description
                end do
            end associate
        end subroutine
    end subroutine

    subroutine categorize(v,owner)
        type(variable), intent(inout) :: v
        character(*), intent(in) :: owner
        v%category='local'
        select case(v%role)
        case (dummy_role)
            v%category='argument'
        case (component_role)
            v%category='component'
        case default
            if (owner/='module') return
            ! Module procedure pointers are documented as data.
            v%category='variable'
            if (v%role==procedure_role.and..not.v%is_pointer) v%category='procedure'
        end select
    end subroutine

    recursive subroutine include_variables(path,text,mask,macros,parent,ok)
        character(*), intent(in) :: path
        character, contiguous, intent(in) :: text(:),mask(:)
        type(macro_table), intent(in) :: macros
        type(source_index) :: idx
        type(unit_doc), intent(inout) :: parent
        logical, intent(out) :: ok
        type(document) :: header
        type(macro_history) :: history
        type(variable), allocatable :: merged(:)
        integer :: k,n
        ! Extension checks already ran when the preprocessor read the header.
        call index_buffer(path,text,idx,ok,standard=.false.,physical_units=.false.,mask=mask,macros=macros)
        if (.not.ok.or.idx%statements==0) return
        call extract(idx%view,history,idx%ends(:idx%lexemes),idx%kinds(:idx%lexemes),header,ok)
        if (.not.ok) return
        n=header%units(0)%count
        if (n==0) return
        allocate(merged(parent%count+n))
        merged(:parent%count)=parent%vars(:parent%count)
        merged(parent%count+1:)=header%units(0)%vars(:n)
        do k=parent%count+1,size(merged)
            associate(v=>merged(k))
                v%origin=path
                if (parent%kind=='type') v%role=component_role
                if (parent%args%has(lower(v%name))) v%role=dummy_role
                call categorize(v,parent%kind)
            end associate
        end do
        call move_alloc(merged,parent%vars)
        parent%count=parent%count+n
    end subroutine

    subroutine check_docs(doc,path,strict,arguments,total,deferred)
        use paths, only: exclusions
        type(exclusions), intent(in) :: deferred
        type(document), intent(in) :: doc
        character(*), intent(in) :: path
        logical, intent(in) :: strict,arguments
        integer, intent(inout) :: total
        type issue
            integer :: line
            character(:), allocatable :: name,kind,source
        end type
        type(issue), allocatable :: issues(:)
        integer :: i,j,k,n
        n=0
        do i=1,ubound(doc%units,1)
            n=n+1+doc%units(i)%count+doc%units(i)%args%n
        end do
        allocate(issues(n))
        n=0
        do i=1,ubound(doc%units,1)
            associate(d=>doc%units(i))
                if (.not.d%documented.and.len(d%name)>0) then
                    if (strict.or.d%kind=='interface'.or.(d%kind=='type'.and..not.d%abstract)) &
                        call missing(d%line,trim(d%kind),d%qualified)
                end if
                do j=1,d%count
                    associate(v=>d%vars(j))
                        if (v%documented.or.v%category=='local') cycle
                        if (v%category=='argument'.and..not.arguments) cycle
                        if (.not.strict) then
                            if (v%category=='procedure'.or.v%category=='binding'.or.v%category=='final-binding') cycle
                            if (v%role==parameter_role.and.d%kind=='module'.and..not.visible(d,lower(v%name))) cycle
                        end if
                        call missing(v%line,trim(v%category),d%qualified//'::'//v%name,v%origin)
                    end associate
                end do
                if (.not.arguments) cycle
                args: do j=1,d%args%n
                    do k=1,d%count
                        if (lower(d%vars(k)%name)==d%args%list(j)%value) cycle args
                    end do
                    call missing(d%line,'argument',d%qualified//'::'//d%args%list(j)%value)
                end do args
            end associate
        end do
        do i=1,n
            print '(a,i0,a)',issues(i)%source//':',issues(i)%line, &
                ': missing-documentation: '//issues(i)%kind//' '//issues(i)%name
        end do
        total=total+n
    contains
        subroutine missing(line,kind,name,origin)
            integer, intent(in) :: line
            character(*), intent(in) :: kind,name
            character(*), optional, intent(in) :: origin
            integer :: pos
            if (present(origin).and..not.strict) then
                if (deferred%matches(origin)) return
            end if
            pos=n+1
            do while(pos>1)
                if (issues(pos-1)%line<line) exit
                if (issues(pos-1)%line==line.and.issues(pos-1)%name<=name) exit
                issues(pos)=issues(pos-1)
                pos=pos-1
            end do
            issues(pos)=issue(line,name,kind,path)
            if (present(origin)) issues(pos)%source=origin
            n=n+1
        end subroutine
    end subroutine
end module
