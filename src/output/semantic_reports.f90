! Reports share the linked index and primary-file numbering used by tag.
module semantic_reports
    use flint_analysis, only: analysis_file, project_lookup
    use flint_semantics, only: semantic_index, span, header_spec, attribute_info, array_info, &
        name_resolution, resolution_label, effect_workspace, statement_effects
    use flint_statements, only: stmt_label, stmt_module, stmt_submodule, stmt_program, stmt_interface, &
        stmt_function, stmt_subroutine, stmt_procedure, stmt_entry, stmt_type, stmt_use, stmt_import
    use association_syntax, only: use_spec, use_item, read_use, next_use_item, import_spec, read_import
    use json_output, only: json_buffer
    use effect_output, only: write_effects
    use flint_effects, only: gap_statement
    use import_usage, only: usage_index
    implicit none
    private
    public :: report_semantics
contains
    subroutine report_semantics(report,json,unused,path,file,lookup)
        character(*), intent(in) :: report,path
        logical, intent(in) :: json,unused
        type(analysis_file), target, intent(in) :: file
        type(project_lookup), optional, target, intent(inout) :: lookup
        type(semantic_index), target :: idx
        type(json_buffer) :: out
        type(statement_effects) :: effects
        type(effect_workspace) :: work
        type(usage_index) :: usage
        integer :: s,current,shift,k,kind,scope,code

        call idx%build(file,lookup=lookup)
        do s=1,idx%count()
            call idx%translate(s,current,shift)
            if (current==0) cycle
            kind=idx%items(s)%kind
            code=idx%items(s)%code+shift
            scope=idx%scopes(current)%scope
            select case(report)
            case('symbols')
                select case(kind)
                case(stmt_module,stmt_submodule,stmt_program,stmt_type,stmt_interface,stmt_function,stmt_subroutine,stmt_procedure)
                    if (idx%items(s)%name>0) then
                        call begin_record(idx%items(s)%name+shift,trim(stmt_label(kind)),idx%spelling(idx%items(s)%name+shift))
                        call finish_record()
                    end if
                end select
                do k=1,idx%entity_count(s)
                    call symbol(k)
                end do
            case('imports')
                if (unused) then
                    if (kind==stmt_use) call unused_imports()
                else if (kind==stmt_use.or.kind==stmt_import) then
                    call imports()
                end if
            case('procedures')
                select case(kind)
                case(stmt_function,stmt_subroutine,stmt_entry)
                    call procedure_header()
                case(stmt_procedure)
                    if (idx%items(s)%closing>0) call procedure_header()
                end select
            case('arguments')
                if (kind==stmt_function.or.kind==stmt_subroutine) call argument_report()
            case('effects')
                call idx%statement_effects(s,effects,work)
                if (effects%count==0) then
                    if (effects%gaps==0) cycle
                    if (.not.json.and.effects%gaps==gap_statement.and..not.idx%items(s)%may_execute) cycle
                end if
                call begin_record(code,trim(stmt_label(kind)))
                call write_effects(out,json,idx,effects)
                call finish_record()
            end select
        end do
    contains
        function tokens(part) result(text)
            type(span), intent(in) :: part
            character(:), allocatable :: text
            integer :: t
            text=''
            if (part%first==0) return
            do t=part%first,part%last
                text=text//idx%spelling(t)
            end do
        end function

        subroutine begin_record(t,label,name)
            integer, intent(in) :: t
            character(*), intent(in) :: label
            character(*), optional, intent(in) :: name
            integer :: line,column,p,a
            character(:), allocatable :: part,owner
            call idx%location(t,line,column)
            owner=''
            p=scope
            do while(p>0)
                a=idx%scopes(p)%name
                if (a>0) then
                    part=idx%spelling(a)
                    if (len(owner)>0) part=part//'::'
                    owner=part//owner
                end if
                p=idx%scopes(p)%scope
            end do
            if (json) then
                call out%string('{"path":',path)
                call out%put(',"line":',line)
                call out%put(',"column":',column)
                call out%put(',"statement":',s)
                call out%string(',"scope":',owner)
                call out%string(',"kind":',label)
                if (present(name)) call out%string(',"name":',name)
            else
                call out%put(path//':',line)
                call out%put(': '//label)
                if (len(owner)>0.or.present(name)) call out%put(' ')
                if (len(owner)>0) then
                    call out%put(owner)
                    if (present(name)) call out%put('::')
                end if
                if (present(name)) call out%put(name)
            end if
        end subroutine

        subroutine finish_record()
            if (json) call out%put('}')
            call out%finish()
        end subroutine

        subroutine symbol(entity)
            integer, intent(in) :: entity
            integer :: t,j
            type(span) :: shape
            type(attribute_info) :: attrs
            type(array_info) :: array
            character(:), allocatable :: role,spec,attr
            call idx%declarator(s,entity,t,shape)
            if (t<=0) return
            attrs=idx%attributes(s,entity)
            array=idx%array(s,entity)
            associate(d=>idx%scopes(current)%decl)
                role='variable'
                if (d%is_procedure) role='procedure'
                if (d%is_parameter) role='parameter'
                if (idx%scopes(scope)%kind==stmt_type) role='component'
                if (attrs%dummy>0) role='dummy'
                if (attrs%result_name>0) role='result'
                spec=tokens(d%spec)
                call begin_record(t,role,idx%spelling(t))
                if (json) then
                    call out%string(',"type":',spec)
                    if (array%rank>=0) call out%put(',"rank":',array%rank)
                    if (array%corank>0) call out%put(',"corank":',array%corank)
                    call out%put(',"attributes":[')
                else
                    call out%put(' : '//spec)
                    if (array%rank>0) call out%put(' rank=',array%rank)
                    if (array%corank>0) call out%put(' corank=',array%corank)
                end if
                if (allocated(d%attributes)) then
                    do j=1,size(d%attributes)
                        attr=tokens(d%attributes(j)%span)
                        if (json) then
                            if (j>1) call out%put(',')
                            call out%string('',attr)
                        else
                            call out%put(', '//attr)
                        end if
                    end do
                end if
                if (json) call out%put(']')
                call finish_record()
            end associate
        end subroutine

        subroutine argument_report()
            character(5), parameter :: modes(0:3)=[character(5)::'','in','out','inout']
            integer, allocatable :: unused_tokens(:),intents(:)
            integer :: j,t
            call idx%unused_arguments(s,unused_tokens,intents)
            scope=current
            do j=1,size(unused_tokens)
                t=unused_tokens(j)
                if (t==0) cycle
                call begin_record(t,'unused argument',idx%spelling(t))
                if (json) then
                    call out%put(',"position":',j)
                    if (intents(j)>0) call out%string(',"intent":',trim(modes(intents(j))))
                else
                    call out%put(' (position ',j)
                    call out%put(')')
                    if (intents(j)>0) call out%put(' intent('//trim(modes(intents(j)))//')')
                end if
                call finish_record()
            end do
        end subroutine

        subroutine procedure_header()
            type(header_spec) :: h
            integer :: t,last,line,column
            character(:), allocatable :: result_name,prefix
            logical :: interface_body
            call idx%header(s,h)
            if (h%name<=0.or.h%name>file%source%index%view%stmt(s+1)) return
            if (unused) then
                if (.not.associated(idx%lookup).or.h%binding%first/=0.or..not.h%complete) return
                if (.not.idx%lookup%unused_procedure(idx%context,current)) return
            end if
            interface_body=idx%scopes(scope)%kind==stmt_interface
            call begin_record(h%name+shift,trim(stmt_label(kind)),idx%spelling(h%name+shift))
            prefix=''
            do t=h%prefix%first,h%prefix%last
                if (t==0) exit
                if (len(prefix)>0) prefix=prefix//' '
                prefix=prefix//idx%spelling(t+shift)
            end do
            if (json) then
                if (unused) call out%put(',"public":true,"unused":true')
                call out%string(',"prefix":',prefix)
                call out%put(',"interface":'//trim(merge('true ','false',interface_body)))
                call out%put(',"complete":'//trim(merge('true ','false',h%complete)))
                call out%put(',"arguments":[')
            else if (kind/=stmt_procedure) then
                call out%put('(')
            end if
            do t=h%arguments%first+1,h%arguments%last-1,2
                if (t>h%arguments%first+1) call out%put(',')
                if (json) then
                    call out%string('',idx%spelling(t+shift))
                else
                    call out%put(idx%spelling(t+shift))
                end if
            end do
            if (json) then
                call out%put(']')
            else if (kind/=stmt_procedure) then
                call out%put(')')
            end if
            if (h%result_name>0) then
                result_name=idx%spelling(h%result_name+shift)
                if (json) then
                    call out%string(',"result":',result_name)
                else
                    call out%put(' result('//result_name//')')
                end if
            end if
            if (.not.json) then
                if (unused) call out%put(' [public, no known consumers]')
                if (len(prefix)>0) call out%put(' ['//prefix//']')
                if (interface_body) call out%put(' [interface]')
                if (.not.h%complete) call out%put(' [incomplete]')
            end if
            last=idx%scopes(current)%closing
            if (last>0) then
                call idx%location(idx%scopes(last)%code,line,column)
                if (json.and.line>0) call out%put(',"end_line":',line)
            end if
            call finish_record()
        end subroutine

        subroutine unused_imports()
            type(use_spec) :: spec
            type(use_item) :: item
            type(name_resolution) :: resolution
            character(:), allocatable :: local,remote,module_name,status
            integer :: cursor
            spec=read_use(idx%context,code,idx%context%stmt(current+1))
            if (spec%only==0) return
            module_name=idx%spelling(spec%module_token)
            cursor=spec%list%first
            do while(next_use_item(idx%context,spec,cursor,item))
                if (item%local%first/=item%local%last) cycle
                local=tokens(item%local)
                if (.not.usage%unused(idx,scope,local)) cycle
                remote=tokens(item%remote)
                resolution=idx%resolve_name(s,local)
                status=trim(resolution_label(resolution%status))
                call begin_record(item%local%first,'unused import',local)
                if (json) then
                    call out%string(',"module":',module_name)
                    call out%string(',"remote":',remote)
                    call out%string(',"resolution":',status)
                    if (resolution%incomplete) call out%put(',"incomplete":true')
                else
                    if (local/=remote) call out%put(' => '//remote)
                    call out%put(' from '//module_name//' ('//status//')')
                end if
                call finish_record()
            end do
        end subroutine

        subroutine imports()
            type(use_spec) :: spec
            type(use_item) :: item
            type(import_spec) :: host
            type(name_resolution) :: resolution
            character(7), parameter :: modes(0:4)=[character(7)::'unknown','all','none','only','named']
            character(:), allocatable :: local,remote,mode,module_name,status
            integer :: last,cursor,t
            logical :: first
            last=idx%context%stmt(current+1)
            call begin_record(code,trim(stmt_label(kind)))
            if (kind==stmt_use) then
                spec=read_use(idx%context,code,last)
                mode='unknown'
                if (spec%module_token>0) then
                    module_name=idx%spelling(spec%module_token)
                    mode=trim(merge('wildcard','only    ',spec%wildcard()))
                    if (json) then
                        call out%string(',"module":',module_name)
                        if (spec%nature>0) call out%string(',"nature":',idx%spelling(spec%nature))
                    else
                        call out%put(' '//module_name)
                    end if
                end if
            else
                host=read_import(idx%context,code,last)
                mode=trim(modes(host%mode))
            end if
            if (json) then
                call out%string(',"mode":',mode)
                call out%put(',"items":[')
            else
                call out%put(' ['//mode//']')
            end if
            first=.true.
            if (kind==stmt_use) then
                cursor=spec%list%first
                do while(next_use_item(idx%context,spec,cursor,item))
                    local=tokens(item%local)
                    remote=tokens(item%remote)
                    status='unknown'
                    resolution=name_resolution()
                    if (item%local%first==item%local%last) then
                        resolution=idx%resolve_name(s,local)
                        status=trim(resolution_label(resolution%status))
                    end if
                    if (json) then
                        if (.not.first) call out%put(',')
                        call out%string('{"local":',local)
                        call out%string(',"remote":',remote)
                        call out%string(',"resolution":',status)
                        if (resolution%incomplete) call out%put(',"incomplete":true')
                        if (allocated(resolution%dependency_path)) &
                            call out%string(',"dependency_path":',resolution%dependency_path)
                        call out%put('}')
                    else
                        call out%put(' '//local)
                        if (local/=remote) call out%put(' => '//remote)
                        call out%put(' ('//status//')')
                    end if
                    first=.false.
                end do
            else
                do t=host%names%first,host%names%last,2
                    if (t==0) exit
                    if (json) then
                        if (.not.first) call out%put(',')
                        call out%string('{"local":',idx%spelling(t))
                        call out%put('}')
                    else
                        call out%put(' '//idx%spelling(t))
                    end if
                    first=.false.
                end do
            end if
            if (json) call out%put(']')
            call finish_record()
        end subroutine
    end subroutine
end module semantic_reports
