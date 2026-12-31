! Project-wide name queries. Keep source snapshots and linked summaries;
! token and syntax tables belong to one selected file at a time.
module symbol_queries
    use iso_fortran_env, only: error_unit
    use command_line, only: cli_options
    use preprocessing, only: string, read_source
    use inclusion, only: include_policy, compose_includes, source_locations
    use flint_analysis, only: analysis_file, analysis_set
    use flint_semantics, only: semantic_index, name_resolution, attribute_info, array_info
    use paths, only: canonical
    use flint_statements, only: stmt_label, stmt_module, stmt_submodule, stmt_program, stmt_type, &
        stmt_interface, stmt_function, stmt_subroutine, stmt_procedure, stmt_use, stmt_assignment, stmt_call
    use association_syntax, only: read_use, use_spec, use_item, next_use_item
    use bulk_scanner, only: lower, matches_key
    use json_output, only: json_buffer
    implicit none
    private
    public :: query_symbols
    type snapshot
        character, allocatable :: bytes(:)
    end type
    type identity
        integer :: file=0,token=0,opening=0
    end type
    type site
        type(identity) :: id
        character(:), allocatable :: path,name,scope,kind
        character(:), allocatable :: spec,attrs
        integer :: rank=-1
        integer :: line=0,column=0
    end type
contains
    logical function same(a,b)
        type(identity), intent(in) :: a,b
        same=a%file==b%file.and.a%token==b%token.and.a%opening==b%opening
    end function

    function qualified(item) result(name)
        type(site), intent(in) :: item
        character(:), allocatable :: name
        name=item%name
        if (len(item%scope)>0) name=item%scope//'::'//name
    end function

    subroutine query_symbols(paths,cli,policy,status)
        type(string), intent(in) :: paths(:)
        type(cli_options), intent(in) :: cli
        class(include_policy), intent(in) :: policy
        integer, intent(out) :: status
        type(analysis_set), target :: project
        type(analysis_file), target :: file
        type(semantic_index) :: idx
        type(source_locations) :: locations
        type(snapshot), allocatable :: sources(:)
        type(site) :: target,other
        type(identity) :: alias
        character(:), allocatable :: key,owner,leaf,at_path
        integer :: i,s,t,scope,code,last,kind,split,hits,at_line,at_column
        logical :: ok,ambiguous
        status=2
        key=lower(cli%query)
        split=index(key,'::',back=.true.)
        owner=''
        leaf=key
        if (split>0) then
            owner=key(:split-1)
            leaf=key(split+2:)
        else if (index(key,':')>0) then
            call parse_position()
            if (.not.ok) then
                write(error_unit,'(a)') 'flint: expected an existing FILE:LINE:COLUMN'
                return
            end if
        end if
        allocate(sources(size(paths)))
        call project%reserve(size(paths))
        do i=1,size(paths)
            call file%load(paths(i)%value,ok,cli%config,includes=policy)
            if (ok) call project%capture(i,file,ok,types=.true.,operands=.false.)
            if (.not.ok) then
                write(error_unit,'(a)') 'flint: cannot index '//paths(i)%value
                return
            end if
            call file%take_snapshot(sources(i)%bytes)
        end do
        call project%link(.true.,ok)
        if (.not.ok) return
        hits=0
        ambiguous=.false.
        do i=1,size(paths)
            call select_source()
            if (.not.ok) return
            if (allocated(at_path)) then
                call locate_query()
            else
                call declarations(.false.)
            end if
            call file%take_snapshot(sources(i)%bytes)
        end do
        if (hits==0.and.alias%file>0.and..not.ambiguous) then
            i=alias%file
            call select_source()
            if (.not.ok) return
            call declarations(.true.)
            call file%take_snapshot(sources(i)%bytes)
        end if
        if (hits>1.or.ambiguous) then
            write(error_unit,'(a)') 'flint: ambiguous name; qualify the declaration: '//key
            if (hits>0) call candidate(target)
            if (hits>1) call candidate(other)
            return
        end if
        if (hits==0) then
            write(error_unit,'(a)') 'flint: no matching definition: '//key
            status=1
            return
        end if
        if (cli%report=='references') then
            do i=1,size(paths)
                call select_source()
                if (.not.ok) return
                call references()
                call file%take_snapshot(sources(i)%bytes)
            end do
        else
            call emit(target)
        end if
        status=0
    contains
        subroutine parse_position()
            integer :: a,b,ios
            ok=.false.
            b=index(key,':',back=.true.)
            a=index(key(:b-1),':',back=.true.)
            if (a<2.or.a+1>=b.or.b==len(key)) return
            if (verify(key(a+1:b-1)//key(b+1:),'0123456789')/=0) return
            read(key(a+1:b-1),*,iostat=ios) at_line
            if (ios/=0) return
            read(key(b+1:),*,iostat=ios) at_column
            if (ios/=0) return
            at_path=canonical(cli%query(:a-1))
            ok=len(at_path)>0.and.at_line>0.and.at_column>0
        end subroutine

        subroutine locate_query()
            character(:), allocatable :: path
            type(identity) :: id
            type(use_spec) :: spec
            type(use_item) :: item
            integer :: line,column,cursor,j
            if (.not.allocated(file%joined%stmt)) then
                if (canonical(paths(i)%value)/=at_path) return
            end if
            associate(v=>idx%context)
                do s=1,size(v%stmt)-1
                    scope=idx%scopes(s)%scope
                    kind=idx%scopes(s)%kind
                    if (kind==stmt_function.or.kind==stmt_subroutine) scope=s
                    do t=v%stmt(s)+1,v%stmt(s+1)
                        if (v%hash(t)==0) cycle
                        call locations%locate(v%source_lo(t),path,line,column)
                        if (line/=at_line.or.column>at_column.or.at_column>=column+v%hi(t)-v%lo(t)) cycle
                        if (canonical(path)/=at_path) cycle
                        if (t==idx%scopes(s)%name) then
                            id=identity(i,0,s)
                        else if (kind==stmt_use) then
                            spec=read_use(v,idx%scopes(s)%code,v%stmt(s+1))
                            cursor=spec%list%first
                            id=identity()
                            do while(next_use_item(v,spec,cursor,item))
                                if (item%local%first/=t.and.item%remote%first/=t) cycle
                                id=resolve(idx%spelling(item%local%first))
                            end do
                        else
                            id=token_identity(t)
                            if (allocated(idx%scopes(s)%decl)) then
                                associate(d=>idx%scopes(s)%decl)
                                    if (allocated(d%entities)) then
                                        do j=1,size(d%entities)
                                            if (d%entities(j)%tokens%first==t) id=identity(i,t,0)
                                        end do
                                    end if
                                end associate
                            end if
                        end if
                        if (id%file==0) cycle
                        if (alias%file>0.and..not.same(id,alias)) ambiguous=.true.
                        alias=id
                    end do
                end do
            end associate
        end subroutine

        subroutine select_source()
            call file%load(paths(i)%value,ok,cli%config,snapshot=sources(i)%bytes)
            if (ok) call compose_includes(paths(i)%value,file%source,cli%config,policy,file%joined,ok,locations,file%mapping)
            if (ok) call project%select_file(i,file,ok)
            if (ok) call idx%build(file,lookup=project%imports)
            if (.not.ok) write(error_unit,'(a)') 'flint: cannot select '//paths(i)%value
        end subroutine

        function scope_name(p) result(name)
            integer, intent(in) :: p
            integer :: j,a
            character(:), allocatable :: name
            name=''
            j=p
            do while(j>0)
                a=idx%scopes(j)%name
                if (a>0) then
                    if (len(name)>0) name='::'//name
                    name=idx%spelling(a)//name
                end if
                j=idx%scopes(j)%scope
            end do
        end function

        function resolve(name) result(id)
            character(*), intent(in) :: name
            type(identity) :: id
            type(name_resolution) :: answer
            answer=project%imports%resolve_name(idx%context,scope,name)
            if (answer%token>0.or.answer%opening>0) id=identity(answer%file,answer%token,answer%opening)
        end function

        function token_identity(token) result(id)
            integer, intent(in) :: token
            type(identity) :: id
            type(name_resolution) :: answer
            integer :: a
            a=token
            do while(a>=idx%context%stmt(s)+3)
                if (idx%spelling(a-1)/='%') exit
                a=a-2
            end do
            if (a==token) then
                id=resolve(idx%spelling(token))
            else if (idx%context%hash(a)/=0) then
                answer=project%imports%resolve_component(idx%context,scope,a,token)
                if (answer%token>0) id=identity(answer%file,answer%token,0)
            end if
        end function

        subroutine declarations(by_id)
            logical, intent(in) :: by_id
            type(identity) :: id
            integer :: n
            associate(v=>idx%context)
                do s=1,size(v%stmt)-1
                    associate(st=>idx%scopes(s))
                        scope=st%scope
                        select case(st%kind)
                        case(stmt_module,stmt_submodule,stmt_program,stmt_type,stmt_interface, &
                             stmt_function,stmt_subroutine,stmt_procedure)
                            if (st%name>0) call consider(st%name,trim(stmt_label(st%kind)),identity(i,0,s),by_id)
                            if (.not.by_id.and.len(owner)>0) then
                                if (lower(scope_name(s))==owner) then
                                    scope=s
                                    id=resolve(leaf)
                                    if (alias%file/=0.and.id%file/=0.and..not.same(alias,id)) ambiguous=.true.
                                    if (id%file/=0) alias=id
                                    scope=st%scope
                                end if
                            end if
                        end select
                        if (.not.allocated(st%decl)) cycle
                        if (.not.allocated(st%decl%entities)) cycle
                        do n=1,size(st%decl%entities)
                            t=st%decl%entities(n)%tokens%first
                            if (t<=0) cycle
                            call consider(t,merge('parameter','variable ',st%decl%is_parameter),identity(i,t,0),by_id,n)
                        end do
                    end associate
                end do
            end associate
        end subroutine

        subroutine consider(token,label,id,by_id,entity)
            integer, intent(in) :: token
            character(*), intent(in) :: label
            type(identity), intent(in) :: id
            logical, intent(in) :: by_id
            integer, optional, intent(in) :: entity
            type(site) :: item
            if (by_id) then
                if (.not.same(alias,id)) return
            else
                associate(v=>idx%context)
                    if (.not.matches_key(v%text,v%lo(token),v%hi(token),leaf)) return
                end associate
                if (len(owner)>0) then
                    if (lower(scope_name(scope))/=owner) return
                end if
            end if
            call describe(item,token,label)
            if (present(entity)) call details(item,entity)
            item%id=id
            hits=hits+1
            if (hits==1) then
                target=item
            else
                other=item
            end if
        end subroutine

        subroutine details(item,entity)
            type(site), intent(inout) :: item
            integer, intent(in) :: entity
            type(attribute_info) :: attrs
            type(array_info) :: array
            integer :: j,a,p,current,shift
            associate(d=>idx%scopes(s)%decl)
                item%spec=''
                item%attrs=''
                do j=d%spec%first,d%spec%last
                    if (j>0) item%spec=item%spec//idx%spelling(j)
                end do
                if (allocated(d%attributes)) then
                    do a=1,size(d%attributes)
                        if (a>1) item%attrs=item%attrs//', '
                        do j=d%attributes(a)%first,d%attributes(a)%last
                            item%attrs=item%attrs//idx%spelling(j)
                        end do
                    end do
                end if
                if (d%is_procedure) item%kind='procedure'
                if (idx%scopes(scope)%kind==stmt_type) item%kind='component'
            end associate
            do p=1,idx%count()
                call idx%translate(p,current,shift)
                if (current/=s) cycle
                array=idx%array(p,entity)
                attrs=idx%attributes(p,entity)
                item%rank=array%rank
                if (attrs%dummy>0) item%kind='dummy'
                if (attrs%result_name>0) item%kind='result'
                exit
            end do
        end subroutine

        subroutine describe(item,token,label)
            type(site), intent(out) :: item
            integer, intent(in) :: token
            character(*), intent(in) :: label
            item%kind=trim(label)
            item%scope=scope_name(scope)
            item%name=idx%spelling(token)
            call locations%locate(idx%context%source_lo(token),item%path,item%line,item%column)
        end subroutine

        subroutine references()
            type(use_spec) :: spec
            type(use_item) :: item
            type(site) :: ref
            type(identity) :: id
            integer :: cursor
            associate(v=>idx%context)
                do s=1,size(v%stmt)-1
                    scope=idx%scopes(s)%scope
                    kind=idx%scopes(s)%kind
                    code=idx%scopes(s)%code
                    last=v%stmt(s+1)
                    if (code<=0.or.code>last) cycle
                    if (kind==stmt_use) then
                        spec=read_use(v,code,last)
                        if (target%kind=='module'.and.spec%module_token>0) then
                            if (lower(idx%spelling(spec%module_token))==lower(target%name)) then
                                call describe(ref,spec%module_token,'import')
                                call emit(ref)
                            end if
                        end if
                        cursor=spec%list%first
                        do while(next_use_item(v,spec,cursor,item))
                            if (item%local%first/=item%local%last.or.item%local%first<=0) cycle
                            id=resolve(idx%spelling(item%local%first))
                            if (.not.same(id,target%id)) cycle
                            call describe(ref,item%remote%first,'import')
                            call emit(ref)
                        end do
                        cycle
                    end if
                    if (kind==stmt_function.or.kind==stmt_subroutine) scope=s
                    do t=code,last
                        if (v%hash(t)==0.or.t==idx%scopes(s)%name) cycle
                        if (t==code.and.kind/=stmt_assignment) cycle
                        if (i==target%id%file.and.t==target%id%token) cycle
                        id=token_identity(t)
                        if (.not.same(id,target%id)) cycle
                        call describe(ref,t,'reference')
                        if (kind==stmt_call.and.t==code+1) ref%kind='call'
                        if (kind==stmt_assignment.and.t==code) ref%kind='write'
                        call emit(ref)
                    end do
                end do
            end associate
        end subroutine

        subroutine candidate(item)
            type(site), intent(in) :: item
            write(error_unit,'(a,i0)') '  '//qualified(item)//'  '//item%path//':',item%line
        end subroutine

        subroutine emit(item)
            type(site), intent(in) :: item
            type(json_buffer) :: out
            character(:), allocatable :: source,notes
            if (cli%report=='inspect') call excerpt(item,source,notes)
            if (cli%json) then
                call out%string('{"path":',item%path)
                call out%put(',"line":',item%line)
                call out%put(',"column":',item%column)
                call out%string(',"name":',item%name)
                call out%string(',"scope":',item%scope)
                call out%string(',"kind":',item%kind)
                call out%string(',"definition":',qualified(target))
                if (allocated(source)) then
                    call out%string(',"declaration":',source)
                    call out%string(',"documentation":',notes)
                    if (allocated(item%spec)) call out%string(',"type":',item%spec)
                    if (allocated(item%attrs)) call out%string(',"attributes":',item%attrs)
                    if (item%rank>=0) call out%put(',"rank":',item%rank)
                end if
                call out%put('}')
                call out%finish()
            else
                print '(a,i0,a,i0,a)',item%path//':',item%line,':',item%column,': '//item%kind//' '//qualified(item)
                if (allocated(source)) then
                    print '(a)',source
                    if (item%rank>=0) print '(a,i0)','rank: ',item%rank
                    if (len(notes)>0) print '(a)',notes
                end if
            end if
        end subroutine

        subroutine excerpt(item,source,notes)
            type(site), intent(in) :: item
            character(:), allocatable, intent(out) :: source,notes
            character, allocatable :: raw(:)
            character(:), allocatable :: line
            integer :: a,b,n,k
            if (item%path==paths(item%id%file)%value) then
                raw=sources(item%id%file)%bytes
            else
                call read_source(item%path,raw)
            end if
            source=''
            notes=''
            if (.not.allocated(raw)) return
            a=1
            do n=1,item%line
                b=a
                do while(b<=size(raw))
                    if (raw(b)==achar(10).or.raw(b)==achar(13)) exit
                    b=b+1
                end do
                line=trim(adjustl(transfer(raw(a:b-1),repeat(' ',b-a))))
                if (n==item%line) then
                    source=line
                else if (index(line,'!')==1) then
                    if (len(notes)>0) notes=notes//achar(10)
                    k=verify(line,'!> ')
                    if (k>0) notes=notes//line(k:)
                else
                    notes=''
                end if
                a=b+1
                if (b<size(raw)) then
                    if (raw(b)==achar(13).and.raw(b+1)==achar(10)) a=a+1
                end if
            end do
        end subroutine
    end subroutine
end module
