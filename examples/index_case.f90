! Check the MOM6 grid convention at each bound array reference.
! The grid policy belongs here; Flint supplies declarations and bindings.
program index_case
    use iso_fortran_env, only: error_unit
    use flint_source, only: lower
    use flint_analysis, only: analysis_file, analysis_set, options, header_cache, project_lookup, analysis_request
    use omp_lib, only: omp_get_max_threads, omp_get_num_procs
    use flint_semantics, only: semantic_index, span, region_list, expression_tree, type_fact, reference_binding, &
                               reference_node, name_node, literal_node, add, subtract, data_binding
    implicit none
    type field
        integer :: token,line
        character(15) :: grid
    end type
    type snapshot
        type(analysis_file) :: file
        type(semantic_index) :: idx
    end type
    type input
        type(snapshot), allocatable :: saved
        logical :: candidate=.false.
        character(:), allocatable :: path
        type(field), allocatable :: fields(:)
        integer :: count=0
    end type
    type finding
        integer :: row,col,d,owner,h
        character :: actual
        character(:), allocatable :: name
    end type
    type report
        type(finding), allocatable :: items(:)
        integer :: count=0,checked(3)=0,problems(3)=0
    end type
    type(input), allocatable, target :: files(:)
    type(report), allocatable :: reports(:)
    type(analysis_set), target :: project
    type(options) :: config
    type(header_cache), target :: cache
    type(analysis_request), parameter :: request=analysis_request(semantic=.true.)
    character(:), allocatable :: arg
    integer :: i,n,checked(3),problems(3),workers,length
    logical :: ok,retain

    n=command_argument_count()
    allocate(files(n),config%dirs(n))
    config%enabled=.true.
    config%cache=>cache
    cache%pinned=.true.
    retain=.false.
    n=0
    i=1
    do while(i<=command_argument_count())
        arg=argument(i)
        if (arg=='--retain') then
            retain=.true.
        else if (index(arg,'-I')==1) then
            if (len(arg)==2) then
                i=i+1
                if (i>command_argument_count()) call usage()
                arg='-I'//argument(i)
            end if
            config%ndirs=config%ndirs+1
            config%dirs(config%ndirs)%value=arg(3:)
        else
            if (len(arg)==0.or.index(arg,'-')==1) call usage()
            n=n+1
            files(n)%path=arg
        end if
        i=i+1
    end do
    if (n==0) call usage()
    checked=0
    problems=0
    ! Collect declarations before checking any clients, in either file order.
    call project%reserve(n)
    call get_environment_variable('OMP_NUM_THREADS',length=length)
    workers=min(n,omp_get_max_threads(),omp_get_num_procs())
    if (length==0) workers=min(workers,6)
    !$omp parallel do schedule(dynamic) num_threads(workers)
    do i=1,n
        call collect(i)
    end do
    !$omp end parallel do
    call project%link(.true.,ok)
    if (.not.ok) stop 2
    allocate(reports(n))
    !$omp parallel num_threads(workers)
    call check_files()
    !$omp end parallel
    ! Retain only findings so a slow file never stalls the other workers.
    do i=1,n
        call emit(i,reports(i))
    end do
    write(error_unit,'(3(i0,a))') sum(problems),' mismatches in ',sum(checked),' checked subscripts across ', &
        sum(files(:n)%count),' grid declarations'
    write(error_unit,'(a,3(i0,a,i0,a))') 'Mismatches/checked: i/I ',problems(1),'/',checked(1), &
        ', j/J ',problems(2),'/',checked(2),', k/K ',problems(3),'/',checked(3),''
    if (any(problems>0)) stop 1
contains
    subroutine usage()
        write(error_unit,'(a)') 'Usage: index_case [--retain] [-I DIR] FILE...'
        stop 2
    end subroutine

    function argument(k) result(value)
        integer, intent(in) :: k
        character(:), allocatable :: value
        integer :: length
        call get_command_argument(k,length=length)
        allocate(character(length) :: value)
        call get_command_argument(k,value)
    end function

    subroutine collect(f)
        integer, intent(in) :: f
        allocate(files(f)%saved)
        call inspect(f,files(f)%saved%file,files(f)%saved%idx)
        if (.not.retain.or..not.files(f)%candidate) deallocate(files(f)%saved)
    end subroutine

    subroutine inspect(f,file,idx)
        integer, intent(in) :: f
        type(analysis_file), target, intent(out) :: file
        type(semantic_index), target, intent(out) :: idx
        type(span) :: shape
        integer :: s,k,t,line,col,total
        character(15) :: grid
        logical :: ok
        call file%load(files(f)%path,ok,config,request)
        if (.not.ok) stop 2
        if (retain) call file%release_tokens()
        call idx%capture_declarations(file,project,f,ok)
        if (.not.ok) then
            write(error_unit,'(a)') files(f)%path//': incomplete scope'
            stop 2
        end if
        total=0
        do s = 1, idx%statement_count()
            total=total+idx%entity_count(s)
            if (.not.files(f)%candidate) files(f)%candidate=idx%may_subscript(s,'ijk')
        end do
        allocate(files(f)%fields(total))
        do s = 1, idx%statement_count()
            do k=1,idx%entity_count(s)
                call idx%declarator(s,k,t,shape)
                if (shape%first==0) cycle
                grid=staggering(idx,shape)
                if (verify(trim(grid),'?')==0) cycle
                call idx%location(t,line,col)
                files(f)%count=files(f)%count+1
                files(f)%fields(files(f)%count)=field(t,line,grid)
            end do
        end do
    end subroutine

    ! Keep unknown dimensions in place. Profiles, vertical slices and
    ! full fields need not store the vertical coordinate in the same slot.
    function staggering(idx,shape) result(grid)
        type(semantic_index), intent(in) :: idx
        type(span), intent(in) :: shape
        character(15) :: grid
        integer :: d,p,start,depth
        character(:), allocatable :: token
        grid=''
        start=shape%first+1
        depth=0
        d=1
        do p=start,shape%last
            call idx%read_token(p,token)
            select case(token)
            case ('(','[')
                depth=depth+1
            case (')',']')
                if (depth==0) then
                    grid(d:d)=direction(idx,start,p-1)
                    return
                end if
                depth=depth-1
            case (',')
                if (depth/=0) cycle
                grid(d:d)=direction(idx,start,p-1)
                if (d==len(grid)) return
                d=d+1
                start=p+1
            end select
        end do
    end function

    character function direction(idx,first,last) result(letter)
        type(semantic_index), intent(in) :: idx
        integer, intent(in) :: first,last
        integer :: p,a,b
        character(:), allocatable :: left,right,word
        letter='?'
        if (last-first>8) return
        left=''
        right=''
        do p=first,last
            call idx%read_token(p,word)
            word=lower(word)
            if (word==':') then
                if (len(left)>0.or.len(right)==0) return
                left=right
                right=''
            else
                right=right//word
            end if
        end do
        a=index(left,'%',back=.true.)
        b=index(right,'%',back=.true.)
        if (left/=''.and.left/='0'.and.left/='1') then
            if (left(:a)/=right(:b)) return
            left=left(a+1:)
        end if
        if (b>0) then
            if (verify(right(:b-1),'abcdefghijklmnopqrstuvwxyz0123456789_')/=0) return
            right=right(b+1:)
        end if
        select case(left//':'//right)
        case ('isd:ied','isc:iec','is:ie')
            letter='i'
        case ('isdb:iedb','iscb:iecb','isq:ieq')
            letter='I'
        case ('jsd:jed','jsc:jec','js:je')
            letter='j'
        case ('jsdb:jedb','jscb:jecb','jsq:jeq')
            letter='J'
        case (':ke',':nk',':nz','1:ke','1:nk','1:nz','ks:ke')
            letter='k'
        case ('0:ke','0:nk','0:nz',':ke+1',':nk+1',':nz+1','1:ke+1','1:nk+1','1:nz+1')
            letter='K'
        end select
    end function

    subroutine check_files()
        type(project_lookup), target :: reader
        integer :: f
        ! The selected file and resolution cache are private to each reader.
        reader=project%imports
        !$omp do schedule(dynamic)
        do f=1,n
            if (.not.files(f)%candidate) cycle
            if (.not.retain) allocate(files(f)%saved)
            call check_file(f,reader,reports(f),files(f)%saved%file,files(f)%saved%idx)
            deallocate(files(f)%saved)
        end do
        !$omp end do
    end subroutine

    subroutine check_file(f,reader,results,file,idx)
        integer, intent(in) :: f
        type(project_lookup), target, intent(inout) :: reader
        type(analysis_file), target, intent(inout) :: file
        type(semantic_index), target, intent(inout) :: idx
        type(region_list) :: list
        type(expression_tree) :: tree
        type(type_fact), allocatable :: facts(:)
        type(reference_binding), allocatable :: binding(:)
        type(report), intent(out) :: results
        logical :: ok
        integer :: s,k,r,base,sub,d,owner,t,h
        if (.not.retain) then
            call file%load(files(f)%path,ok,config,request)
            if (.not.ok) stop 2
        end if
        call file%select_view(reader,f,ok)
        if (.not.ok) then
            write(error_unit,'(a)') files(f)%path//': project changed during analysis'
            stop 2
        end if
        if (retain) then
            call idx%resolve_declarations(reader)
        else
            call idx%build(file,lookup=reader)
        end if
        do s = 1, idx%statement_count()
            if (.not.idx%may_subscript(s,'ijk')) cycle
            call idx%regions(s,list,access=.true.)
            do k=1,list%count
                if (.not.idx%may_subscript(s,'ijk',list%items(k))) cycle
                call idx%expression(s,list%items(k),tree,facts,binding,resolve_data=.true.)
                if (tree%root==0) cycle
                do r=1,tree%count
                    if (tree%nodes(r)%kind/=reference_node.or.binding(r)%kind/=data_binding) cycle
                    base=tree%nodes(r)%child
                    if (tree%nodes(base)%kind/=name_node) cycle
                    call idx%declaration(binding(r),owner,t)
                    if (t==0) cycle
                    if (owner==0) owner=f
                    h=find_field(files(owner),t)
                    if (h==0) cycle
                    sub=tree%nodes(base)%next
                    do d=1,len_trim(files(owner)%fields(h)%grid)
                        if (sub==0) exit
                        if (files(owner)%fields(h)%grid(d:d)/='?') call check_axis(results,idx,tree,base,sub,d,owner,h)
                        sub=tree%nodes(sub)%next
                    end do
                end do
            end do
        end do
    end subroutine

    integer function find_field(source,t) result(id)
        type(input), intent(in) :: source
        integer, intent(in) :: t
        integer :: a,b,m
        id=0
        a=1
        b=source%count
        do while(a<=b)
            m=a+(b-a)/2
            if (source%fields(m)%token==t) then
                id=m
                return
            else if (source%fields(m)%token<t) then
                a=m+1
            else
                b=m-1
            end if
        end do
    end function

    subroutine check_axis(results,idx,tree,base,sub,d,owner,h)
        type(report), intent(inout) :: results
        integer, intent(in) :: base,sub,d,owner,h
        type(semantic_index), intent(inout) :: idx
        type(expression_tree), intent(in) :: tree
        character(:), allocatable :: actual
        type(finding), allocatable :: more(:)
        integer :: node,offset,t,row,col,axis
        logical :: exact
        node=sub
        if (tree%nodes(sub)%kind==add.or.tree%nodes(sub)%kind==subtract) then
            node=tree%nodes(sub)%child
            offset=tree%nodes(node)%next
            if (tree%nodes(offset)%kind/=literal_node) return
            call idx%read_token(tree%nodes(offset)%token,actual)
            if (verify(actual,'0123456789')/=0) return
        end if
        if (tree%nodes(node)%kind/=name_node) return
        t=tree%nodes(node)%token
        call idx%read_token(t,actual)
        if (lower(actual)/=lower(files(owner)%fields(h)%grid(d:d))) return
        call idx%location(t,row,col,exact)
        if (.not.exact) return
        axis=index('ijk',lower(actual))
        results%checked(axis)=results%checked(axis)+1
        if (actual==files(owner)%fields(h)%grid(d:d)) return
        results%problems(axis)=results%problems(axis)+1
        if (.not.allocated(results%items)) allocate(results%items(16))
        if (results%count==size(results%items)) then
            allocate(more(2*results%count))
            more(:results%count)=results%items
            call move_alloc(more,results%items)
        end if
        results%count=results%count+1
        associate(hit=>results%items(results%count))
            hit%row=row
            hit%col=col
            hit%d=d
            hit%owner=owner
            hit%h=h
            hit%actual=actual
            call idx%read_token(tree%nodes(base)%token,hit%name)
        end associate
    end subroutine

    subroutine emit(f,results)
        integer, intent(in) :: f
        type(report), intent(in) :: results
        integer :: j
        checked=checked+results%checked
        problems=problems+results%problems
        do j=1,results%count
            associate(hit=>results%items(j))
                associate(decl=>files(hit%owner)%fields(hit%h))
                    print '(a,i0,a,i0,3a,i0,8a,i0,a)',files(f)%path//':',hit%row,':',hit%col,': ', &
                        hit%name,' dimension ',hit%d,': saw ',hit%actual,', expected ', &
                        decl%grid(hit%d:hit%d),' (',trim(decl%grid),' bounds at ',files(hit%owner)%path//':',decl%line,')'
                end associate
            end associate
        end do
    end subroutine
end program
