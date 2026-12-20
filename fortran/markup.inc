    ! Comment frontends for the reST writer. A block's own indentation is
    ! independent of the indentation imposed by its enclosing API entry.
    function stripped(text) result(out)
        character(*), intent(in) :: text
        character(:), allocatable :: out
        character(*), parameter :: ws=' '//achar(9)//lf//achar(13)
        integer :: i
        i=verify(text,ws)
        out=''
        if (i>0) out=text(i:verify(text,ws,back=.true.))
    end function

    function replace_all(text,old,new) result(out)
        character(*), intent(in) :: text,old,new
        character(:), allocatable :: out
        integer :: i,j
        out=''
        i=1
        do
            j=index(text(i:),old)
            if (j==0) exit
            out=out//text(i:i+j-2)//new
            i=i+j-1+len(old)
        end do
        out=out//text(i:)
    end function

    integer function line_end(text,start) result(last)
        character(*), intent(in) :: text
        integer, intent(in) :: start
        last=index(text(start:),lf)
        if (last==0) then
            last=len(text)
        else
            last=start+last-2
        end if
    end function

    function dedent(text) result(out)
        character(*), intent(in) :: text
        character(:), allocatable :: out,prefix
        integer :: i,j,k,m,n
        i=1
        do while(i<=len(text))
            j=line_end(text,i)
            k=verify(text(i:j),' '//achar(9))
            if (k>0) then
                if (.not.allocated(prefix)) prefix=text(i:i+k-2)
                n=min(len(prefix),k-1)
                do m=1,n
                    if (prefix(m:m)/=text(i+m-1:i+m-1)) exit
                end do
                prefix=prefix(:m-1)
            end if
            i=j+2
        end do
        out=''
        if (.not.allocated(prefix)) return
        i=1
        do while(i<=len(text))
            j=line_end(text,i)
            if (verify(text(i:j),' '//achar(9))>0) out=out//text(i+len(prefix):j)
            if (len(out)>0) out=out//lf
            i=j+2
        end do
        out=out(:verify(out,lf,back=.true.))
    end function

    function indented(text,pad) result(out)
        character(*), intent(in) :: text,pad
        character(:), allocatable :: out
        integer :: i,j
        if (len(pad)==0.or.len(text)==0) then
            out=text
            return
        end if
        out=''
        i=1
        do while(i<=len(text))
            j=line_end(text,i)
            if (j>=i) out=out//pad//text(i:j)
            if (j<len(text)) out=out//lf
            i=j+2
        end do
    end function

    integer function skip_space(text,pos) result(i)
        character(*), intent(in) :: text
        integer, intent(in) :: pos
        i=pos
        do while(i<=len(text))
            if (iachar(text(i:i))>32) exit
            i=i+1
        end do
    end function

    integer function word_end(text,pos,extra) result(i)
        character(*), intent(in) :: text,extra
        integer, intent(in) :: pos
        i=pos
        do while(i<=len(text))
            select case(text(i:i))
            case ('A':'Z','a':'z','0':'9','_')
            case default
                if (index(extra,text(i:i))==0) exit
            end select
            i=i+1
        end do
    end function

    subroutine markup_error(file,message)
        character(*), intent(in) :: file,message
        write(error_unit,'(a)') file//': '//message
        stop 2,quiet=.true.
    end subroutine

    ! Protect recognized inline constructs from plain-text escaping. Sentinels
    ! on either side of a prose fragment preserve spaces at markup boundaries.
    function inline_markup(text,file) result(out)
        character(*), intent(in) :: text,file
        character(:), allocatable :: out,value,cmd,body,tag,mark,url,raw,folded,chunk
        integer :: i,j,k,p,q,start,next,n
        logical :: boundary
        out=''
        n=len(text)
        if (scan(text,slash//'@<`[*&')==0) then
            out=plain(text,'')
            return
        end if
        folded=lower(text)
        start=1
        i=1
        do while(i<=n)
            next=i+1
            value=''
            select case(text(i:i))
            case (slash,'@')
                if (i==n) then
                    i=i+1
                    cycle
                end if
                if (text(i:i)=='@'.and.i>1) then
                    if (word_end(text,i-1,'')>i-1) then
                        i=i+1
                        cycle
                    end if
                end if
                if (index(text(i:),slash//'f$')==1) then
                    j=index(text(i+3:),slash//'f$')
                    if (j==0) call markup_error(file,'Unsupported Doxygen command: '//slash//'f')
                    j=i+2+j
                    body=stripped(text(i+3:j-1))
                    body=replace_all(body,lf,' ')
                    body=replace_all(body,achar(9),' ')
                    do while(index(body,'  ')>0)
                        body=replace_all(body,'  ',' ')
                    end do
                    value=':math:`'//body//'`'
                    next=j+3
                else if (text(i:i)==slash.and.index('@#$&()',text(i+1:i+1))>0) then
                    value=text(i+1:i+1)
                    if (index('#$&',value)>0) value=slash//value
                    next=i+2
                else
                    j=word_end(text,i+1,'')
                    if (j>i+1) then
                        cmd=text(i+1:j-1)
                        p=skip_space(text,j)
                        if (p==j.or.p>n) call markup_error(file,'Unsupported Doxygen command: '//text(i:j-1))
                        select case(cmd)
                        case ('ref','cite')
                            next=word_end(text,p,':.-')
                            if (next==p) call markup_error(file,'Invalid reference: '//text(i:))
                            q=next-1
                            do while(q>=p)
                                if (text(q:q)/='.') exit
                                q=q-1
                            end do
                            value=':'//cmd//':`'//text(p:q)//'`'
                            if (q<next-1) value=value//'.'
                        case ('c','p','a','e','em','b')
                            next=p
                            do while(next<=n)
                                if (iachar(text(next:next))<=32) exit
                                next=next+1
                            end do
                            body=text(p:next-1)
                            if (cmd=='c'.or.cmd=='p') then
                                value='``'//body//'``'
                            else
                                mark=repeat('*',merge(2,1,cmd=='b'))
                                value=mark//plain(body,'')//mark
                            end if
                        case default
                            call markup_error(file,'Unsupported Doxygen command: '//text(i:j-1))
                        end select
                    end if
                end if
            case ('`')
                j=index(text(i+1:),'`')
                if (j>1) then
                    value='``'//text(i+1:i+j-1)//'``'
                    next=i+j+1
                end if
            case ('[')
                j=index(text(i+1:),']')
                if (j>1.and.i+j<n) then
                    j=i+j
                    if (text(j+1:j+1)=='(') then
                        q=index(text(j+2:),')')
                        if (q>1) then
                            next=j+q+2
                            url=text(j+2:next-2)
                            body=text(i+1:j-1)
                            if (index(url,'@ref ')==1.or.index(url,slash//'ref ')==1) then
                                value=':ref:`'//body//' <'//stripped(url(6:))//'>`'
                            else
                                value='`'//plain(body,'')//' <'//url//'>`__'
                            end if
                        end if
                    end if
                end if
            case ('<')
                j=index(text(i:),'>')+i-1
                if (j>i) then
                    tag=folded(i+1:j-1)
                    if (index(tag,'a href=')==1) tag='a'
                    select case(tag)
                    case ('a','code','tt','em','i','b','strong','sub','sup')
                        q=index(folded(j+1:),'</'//tag//'>')
                        if (q>0) then
                            body=text(j+1:j+q-1)
                            next=j+q+3+len(tag)
                            select case(tag)
                            case ('a')
                                p=scan(text(i:j),'"''')
                                k=scan(text(i:j),'"''',back=.true.)
                                if (k>p.and.p>0) value='`'//plain(body,'')//' <'//text(i+p:i+k-2)//'>`__'
                            case ('code','tt')
                                value='``'//body//'``'
                            case ('em','i')
                                value='*'//body//'*'
                            case ('b','strong')
                                value='**'//body//'**'
                            case ('sub','sup')
                                value=':'//tag//':`'//body//'`'
                            end select
                        end if
                    end select
                end if
            case ('*')
                boundary=i==1
                if (i>1) boundary=word_end(text,i-1,'')==i-1
                if (boundary.and.i<n) then
                    mark='*'
                    if (text(i+1:i+1)=='*') mark='**'
                    p=i+len(mark)
                    if (p<n) then
                        if (iachar(text(p:p))>32) then
                            do j=p+1,n-len(mark)+1
                                if (text(j:j)==lf) exit
                                if (text(j:j+len(mark)-1)/=mark.or.iachar(text(j-1:j-1))<=32) cycle
                                if (word_end(text,j+len(mark),'')/=j+len(mark)) cycle
                                value=mark//plain(text(p:j-1),'')//mark
                                next=j+len(mark)
                                exit
                            end do
                        end if
                    end if
                end if
            end select
            if (len(value)==0) then
                i=i+1
                cycle
            end if
            call flush_text(i,.true.)
            out=out//value
            i=next
            start=i
        end do
        call flush_text(n+1,.false.)
    contains
        subroutine flush_text(last,more)
            integer, intent(in) :: last
            logical, intent(in) :: more
            if (start>=last) return
            raw=text(start:last-1)
            if (index(raw,'&')>0) then
                raw=replace_all(raw,'&lt;','<')
                raw=replace_all(raw,'&gt;','>')
                raw=replace_all(raw,'&quot;','"')
                raw=replace_all(raw,'&apos;',"'")
                raw=replace_all(raw,'&amp;','&')
            end if
            ! Mixed letters and digits cannot look like a list marker.
            if (start>1) raw='x0'//raw
            if (more) raw=raw//'x'
            chunk=plain(raw,'')
            out=out//chunk(merge(3,1,start>1):len(chunk)-merge(1,0,more))
        end subroutine
    end function

    subroutine add_block(out,block)
        character(:), allocatable, intent(inout) :: out
        character(*), intent(in) :: block
        if (len(block)==0) return
        if (len(out)>0) out=out//lf//lf
        out=out//block
    end subroutine

    function paragraph(text,file) result(out)
        character(*), intent(in) :: text,file
        character(:), allocatable :: out,line,part,bullet
        integer :: i,j,k,p
        out=''
        if (index(text,'--o--')>0.or.index(text,'|--')>0.or.index(text,'--|')>0.or. &
            index(text,'|+-')>0.or.index(text,'-+|')>0.or.index(text,'|++')>0.or.index(text,'++|')>0) then
            out='.. code-block:: text'//lf//lf//indented(dedent(text),'   ')
            return
        end if
        i=1
        part=''
        bullet=''
        do while(i<=len(text))
            j=line_end(text,i)
            line=stripped(text(i:j))
            k=verify(line,'0123456789')
            p=0
            if (k>0.and.k<len(line)) then
                if (iachar(line(k+1:k+1))<=32) then
                    if (k==1.and.index('-+*',line(1:1))>0) p=1
                    if (k>1.and.index('.)',line(k:k))>0) p=k
                end if
            end if
            if (p>0) then
                if (len(part)>0) call add_block(out,bullet//inline_markup(part,file))
                bullet=line(:p)//' '
                part=stripped(line(p+1:))
            else
                if (len(part)>0) part=part//' '
                part=part//line
            end if
            i=j+2
        end do
        if (len(bullet)==0) then
            out=inline_markup(text,file)
        else
            call add_block(out,bullet//inline_markup(part,file))
        end if
    end function

    ! Pipe separators inside an inline formula (absolute values) are data.
    function table_row(line,cols,file) result(row)
        character(*), intent(in) :: line,file
        integer, intent(inout) :: cols
        character(:), allocatable :: row
        integer :: i,start,n
        logical :: math
        row=''
        n=0
        start=2
        math=.false.
        do i=2,len(line)
            if (index(line(i:),slash//'f$')==1) math=.not.math
            if (math.or.line(i:i)/='|') cycle
            n=n+1
            row=row//lf//merge('   * - ','     - ',n==1)//inline_markup(stripped(line(start:i-1)),file)
            start=i+1
        end do
        if (cols==0) cols=n
        if (n/=cols) call markup_error(file,'Inconsistent Doxygen table column count')
    end function

    subroutine paragraphs(text,file,out)
        character(*), intent(in) :: text,file
        character(:), allocatable, intent(inout) :: out
        character(:), allocatable :: line,rows,options
        integer :: i,j,start,n,cols
        logical :: table
        i=1
        start=1
        n=0
        cols=0
        rows=''
        options=''
        do while(i<=len(text)+1)
            j=line_end(text,i)
            line=stripped(text(i:j))
            table=.false.
            if (len(line)>=2) table=line(1:1)=='|'.and.line(len(line):)=='|'
            if (n>0.and..not.table) then
                call add_block(out,'.. list-table::'//lf//options//trim(rows))
                rows=''
                options=''
                cols=0
                n=0
            end if
            if (table.or.len(line)==0) then
                if (i>start) call add_block(out,paragraph(text(start:i-2),file))
                if (table) then
                    n=n+1
                    if (n==2.and.verify(line,'|: -')==0) then
                        options='   :header-rows: 1'//lf
                    else
                        rows=rows//table_row(line,cols,file)
                    end if
                end if
                start=j+2
            end if
            i=j+2
        end do
        if (start<=len(text)) call add_block(out,paragraph(text(start:),file))
        if (n>0) call add_block(out,'.. list-table::'//lf//options//trim(rows))
    end subroutine

    function equation(body,environment) result(block)
        character(*), intent(in) :: body,environment
        character(:), allocatable :: block,name,content,adjusted
        integer :: i,j,k
        name=environment
        content=stripped(body)
        if (index(name,'eqnarray')==1) then
            adjusted=''
            i=1
            do while(i<=len(content))
                j=index(content(i:),'&')
                if (j==0) exit
                j=i+j-1
                k=index(content(j+1:),'&')
                if (k==0) exit
                adjusted=adjusted//content(i:j)//stripped(content(j+1:j+k-1))
                i=j+k+1
            end do
            content=adjusted//content(i:)
        end if
        select case(name)
        case ('eqnarray','eqnarray*','align','align*')
            name='aligned'
        end select
        if (len(name)>0) then
            content=slash//'begin{'//name//'}'//lf//content//lf//slash//'end{'//name//'}'
        else
            content=stripped(dedent(body))
        end if
        content=replace_all(content,repeat(slash,4),repeat(slash,2))
        block='.. math::'//lf//lf//indented(content,'   ')
    end function

    function doxygen(text,file) result(out)
        character(*), intent(in) :: text,file
        character(:), allocatable :: out,pending,cmd,block,title,name,closing,env,body,label,attr
        integer :: i,j,k,q,p,n,start,finish
        logical :: remark
        out=''
        pending=''
        remark=.false.
        start=1
        i=1
        n=len(text)
        do while(i<=n)
            if (text(i:i)=='<') then
                j=index(text(i:),'>')
                if (j>=4.and.j<=6) then
                    select case(lower(text(i:i+j-1)))
                    case ('<br>','<br/>','<br />')
                        pending=pending//text(start:i-1)//lf//lf
                        i=i+j
                        start=i
                        cycle
                    end select
                end if
            end if
            if (text(i:i)/=slash.and.text(i:i)/='@') then
                i=i+1
                cycle
            end if
            if (i>1.and.text(i:i)=='@') then
                if (text(i-1:i-1)==slash.or.word_end(text,i-1,'')>i-1) then
                    i=i+1
                    cycle
                end if
            end if
            j=word_end(text,i+1,'')
            cmd=text(i+1:j-1)
            p=skip_space(text,j)
            block=''
            select case(cmd)
            case ('code','verbatim')
                if (cmd=='code'.and.index(text(j:),'{')==1) then
                    k=index(text(j:),'}')
                    if (k>0) j=j+k
                end if
                do while(j<=n)
                    if (index(' '//achar(9),text(j:j))==0) exit
                    j=j+1
                end do
                if (index(text(j:),lf)==1) j=j+1
                closing='end'//cmd
                k=index(text(j:),slash//closing)
                q=index(text(j:),'@'//closing)
                if (k==0.or.(q>0.and.q<k)) k=q
                if (k==0) call markup_error(file,'Unsupported Doxygen command: '//text(i:i+len(cmd)))
                k=j+k-1
                block='.. code-block:: text'//lf//lf//indented(dedent(text(j:k-1)),'   ')
                finish=k+len(closing)+1
            case ('f')
                if (j>n.or.text(i:i)/=slash) call markup_error(file,'Unsupported Doxygen command: '//text(i:j-1))
                env=''
                select case(text(j:j))
                case ('$')
                    k=index(text(j+1:),slash//'f$')
                    if (k==0) call markup_error(file,'Unsupported Doxygen command: '//slash//'f')
                    i=j+k+3
                    cycle
                case ('[')
                    closing=slash//'f]'
                    j=j+1
                case ('{')
                    closing=slash//'f}'
                    k=index(text(j:),'}')
                    if (k==0) call markup_error(file,'Invalid Doxygen math environment')
                    env=text(j+1:j+k-2)
                    j=j+k
                    if (index(text(j:),'{')==1) j=j+1
                case default
                    call markup_error(file,'Unsupported Doxygen command: '//slash//'f')
                end select
                k=index(text(j:),closing)
                if (k==0) call markup_error(file,'Unsupported Doxygen command: '//slash//'f')
                k=j+k-1
                block=equation(text(j:k-1),env)
                finish=k+3
            case ('namespace','anchor','section','subsection','subsubsection')
                k=word_end(text,p,'')
                if (k==p) call markup_error(file,'Invalid Doxygen target: '//cmd)
                name=text(p:k-1)
                block='.. _'//name//':'
                finish=k
                if (index(cmd,'section')>0) then
                    q=skip_space(text,k)
                    finish=line_end(text,q)+1
                    title=inline_markup(text(q:finish-1),file)
                    block=block//lf//lf//'.. rubric:: '//title
                end if
            case ('brief','details')
                pending=pending//text(start:i-1)
                start=p
                i=p
                cycle
            case ('author','authors','date','note','warning','todo','remark','return','returns','see','sa','param')
                label=achar(iachar(cmd(1:1))-32)//cmd(2:)
                if (cmd=='param') then
                    attr=''
                    if (index(text(j:),'[')==1) then
                        k=index(text(j:),']')
                        if (k==0) call markup_error(file,'Invalid Doxygen parameter')
                        attr=' '//text(j:j+k-1)
                        p=skip_space(text,j+k)
                    end if
                    k=word_end(text,p,'')
                    if (k==p) call markup_error(file,'Invalid Doxygen parameter')
                    label='Parameter '//text(p:k-1)//attr
                    p=skip_space(text,k)
                else
                    if (cmd=='remark') remark=.true.
                    if (index(text(p:),'{')==1) p=p+1
                end if
                pending=pending//text(start:i-1)//lf//lf//label//': '
                start=p
                i=p
                cycle
            case ('image')
                if (index(text(p:),'html ')/=1) call markup_error(file,'Unsupported Doxygen image')
                p=skip_space(text,p+4)
                k=p
                do while(k<=n)
                    if (iachar(text(k:k))<=32) exit
                    k=k+1
                end do
                finish=line_end(text,k)+1
                title=stripped(text(k:finish-1))
                title=title(max(1,verify(title,'"')):verify(title,'"',back=.true.))
                block='.. figure:: '//text(p:k-1)//lf//lf//'   '//inline_markup(title,file)
            case default
                i=j
                cycle
            end select
            pending=pending//text(start:i-1)
            call paragraphs(pending,file,out)
            pending=''
            if (index(block,'.. _')==1.and.index(block,lf)>0) then
                body=block(:index(block,lf)-1)
                if (len(out)>=len(body)) then
                    if (out(len(out)-len(body)+1:)==body) block=block(len(body)+2:)
                end if
            end if
            call add_block(out,block)
            i=finish
            start=i
        end do
        pending=pending//text(start:)
        if (remark) then
            k=verify(pending,' '//lf//achar(9),back=.true.)
            if (k>0) then
                if (pending(k:k)=='}') pending=pending(:k-1)
            end if
        end if
        call paragraphs(pending,file,out)
    end function
