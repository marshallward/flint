module tagging
    use iso_fortran_env, only: output_unit
    use syntax, only: statement, classify
    use flint_semantics, only: semantic_index, analysis_file, dependency_cursor
    use flint_semantics, only: coshape_spec, format_spec, header_spec
    use flint_semantics, only: statement_form, scope_parts, array_spec, expression_requirement
    use flint_lexical, only: lexical_form, spelling_part
    use flint_standards, only: language_profile, feature_list, collect_features, catalog, feature
    use frontend, only: token_view
    use declarations, only: span
    use expansion, only: semantic_source
    use inclusion, only: primary_map, compose_includes, include_policy, source_locations
    use preprocessing, only: options
    use project, only: project_lookup
    use expression_regions, only: region_list
    use expressions, only: expression_tree, node_label, name_node, literal_node, &
                           reference_node, keyword_node, control_node, defined_unary, defined_binary
    use symbols, only: data_binding, procedure_binding, intrinsic_binding
    use symbols, only: complex_part_binding, type_parameter_binding
    use expression_types, only: type_fact, type_label, derived, unknown
    use expression_types, only: reference_binding
    use expression_access, only: access_label, write_value
    use flint_roles, only: role_label
    use expression_access, only: statement_access, access_part, reason_label, dependency_kind, image_token
    use expressions, only: triplet_node, type_spec_node, implied_do_node, absent_node
    use expressions, only: image_node, stat_node, team_node, team_number_node, notify_node, multiple_node, multiple_triplet_node
    use flint_statements, only: stmt_assignment, stmt_entry, stmt_format, stmt_function, stmt_interface, stmt_label, &
        stmt_module, stmt_procedure, stmt_program, stmt_submodule, stmt_subroutine
    implicit none
    private
    public :: tag_source, tag_options, quoted, list_features, tag_expanded
    type, extends(include_policy) :: all_headers
    contains
        procedure :: owned => include_all
    end type
    type tag_options
        type(language_profile) :: profile
        logical :: features=.false.,inventory=.false.,list_features=.false.
        logical :: access=.false.
        logical :: expanded=.false.,grammar=.false.
        logical :: dependencies=.false.,unresolved=.false.
        logical :: expressions=.false., trees=.false., compact=.false., ascii=.false., types=.false.
        integer :: first=0,last=huge(0)
    end type
contains
    logical function include_all(self,name)
        class(all_headers), intent(in) :: self
        character(*), intent(in) :: name
        include_all=.true.
    end function

    ! A composed view has its own occurrence numbering. Display the
    ! origin of each statement, never a synthetic byte range for edits.
    subroutine tag_expanded(json,settings,path,file,config,ok)
        logical, intent(in) :: json
        type(tag_options), intent(in) :: settings
        character(*), intent(in) :: path
        type(analysis_file), target, intent(inout) :: file
        type(options), intent(in) :: config
        logical, intent(out) :: ok
        type(all_headers) :: policy
        type(source_locations) :: locations
        type(semantic_source), pointer :: v
        type(statement), allocatable :: items(:)
        character(:), allocatable :: origin,word
        integer :: s,t,a,b,line
        call compose_includes(path,file%source,config,policy,file%joined,ok,locations)
        if (.not.ok) return
        v=>file%source%index%view
        if (allocated(file%joined%stmt)) v=>file%joined
        call classify(v%text,v%lo,v%hi,v%hash,v%stmt,v%units,items)
        do s=1,size(v%stmt)-1
            a=v%stmt(s)+1
            b=v%stmt(s+1)
            if (a>b) cycle
            call locations%locate(v%source_lo(a),origin,line)
            if (line<settings%first.or.line>settings%last) cycle
            if (json) then
                write(output_unit,'(a,i0,a,i0,a)',advance='no') '{"driver":'//quoted(path)//',"path":'//quoted(origin)// &
                    ',"line":',line,',"statement":',s,',"kind":"'//trim(stmt_label(items(s)%kind))//'","tokens":['
            else
                write(output_unit,'(a,i0,a)',advance='no') origin//':',line,':'
            end if
            do t=a,b
                word=transfer(v%text(v%lo(t)+1:v%hi(t)),repeat(' ',v%hi(t)-v%lo(t)))
                if (json) then
                    if (t>a) write(output_unit,'(a)',advance='no') ','
                    write(output_unit,'(a)',advance='no') quoted(word)
                else
                    write(output_unit,'(a)',advance='no') ' '//word
                end if
            end do
            if (json) write(output_unit,'(a)',advance='no') ']}'
            write(output_unit,'()')
        end do
    end subroutine

    subroutine list_features(json,profile)
        logical, intent(in) :: json
        type(language_profile), intent(in) :: profile
        integer :: id
        do id=1,size(catalog)
            if (json) write(output_unit,'(a)',advance='no') '{'
            call report_feature(json,profile,id)
        end do
    end subroutine

    subroutine report_feature(json,profile,id)
        logical, intent(in) :: json
        type(language_profile), intent(in) :: profile
        integer, intent(in) :: id
        type(feature) :: f
        logical :: allowed
        character(16) :: status
        f=catalog(id)
        allowed=profile%permits(id)
        status=profile%status(id)
        if (json) then
            write(output_unit,'(a,i0)',advance='no') '"feature":"'//trim(f%name)// &
                '","status":"'//trim(status)//'","introduced":',f%introduced
            if (f%obsolescent/=0) write(output_unit,'(a,i0)',advance='no') ',"obsolescent":',f%obsolescent
            if (f%deleted/=0) write(output_unit,'(a,i0)',advance='no') ',"deleted":',f%deleted
            write(output_unit,'(a)') ',"allowed":'//trim(merge('true ','false',allowed))//'}'
        else
            write(output_unit,'(a,i0)',advance='no') trim(f%name)//' ('//trim(status)//'; introduced ',f%introduced
            if (f%obsolescent/=0) write(output_unit,'(a,i0)',advance='no') ', obsolescent ',f%obsolescent
            if (f%deleted/=0) write(output_unit,'(a,i0)',advance='no') ', deleted ',f%deleted
            print '(a)',trim(merge('): allowed ','): disabled',allowed))
        end if
    end subroutine

    function quoted(path) result(value)
        character(*), intent(in) :: path
        character(:), allocatable :: value
        integer :: j, pos
        allocate(character(6*len(path)+2) :: value)
        value(1:1) = '"'
        pos = 2
        do j = 1,len(path)
            select case (path(j:j))
            case ('"',achar(92))
                value(pos:pos+1) = achar(92)//path(j:j)
                pos = pos+2
            case (achar(0):achar(31))
                write(value(pos:pos+5),'(a,z4.4)') achar(92)//'u',iachar(path(j:j))
                pos = pos+6
            case default
                value(pos:pos) = path(j:j)
                pos = pos+1
            end select
        end do
        value = value(:pos-1)//'"'
    end function

    subroutine tag_source(json,options,path,file,lookup,issues)
        logical, intent(in) :: json
        type(tag_options), intent(in) :: options
        character(*), intent(in) :: path
        type(analysis_file), target, intent(in) :: file
        type(project_lookup), optional, target, intent(inout) :: lookup
        logical, intent(out) :: issues
        type(semantic_index), target :: idx
        type(token_view) :: v
        call file%tokens(v)
        call idx%build(file,options%trees,options%types,lookup)
        call render(json,options,path,file%source%text,v%source_lo,v%source_hi,v%stmt,file%source%index%view, &
                    file%joined,file%mapping,lookup,idx,issues)
    end subroutine

    subroutine render(json,options,path,text,lo,hi,stmt,view,joined,mapping,lookup,idx,issues)
        logical, intent(out) :: issues
        type(semantic_index), target, intent(inout) :: idx
        logical, intent(in) :: json
        type(tag_options), intent(in) :: options
        type(semantic_source), target, intent(in) :: view,joined
        type(primary_map), intent(in) :: mapping
        type(project_lookup), optional, intent(inout) :: lookup
        type(semantic_source), pointer :: context
        character(*), intent(in) :: path
        character, intent(in) :: text(:)
        integer, intent(in) :: lo(:),hi(:),stmt(:)
        type(statement), pointer :: items(:)
        type(statement), pointer :: scopes(:)
        integer :: current,shift
        type(region_list) :: regions
        type(feature_list) :: features
        type(expression_tree) :: tree
        type(type_fact), allocatable :: facts(:)
        type(reference_binding), allocatable :: bindings(:)
        integer, allocatable :: binding_kinds(:)
        integer, allocatable :: access(:)
        logical, allocatable :: selectors(:)
        type(statement_access) :: uses
        type(dependency_cursor) :: cursor
        character(6), parameter :: slots(3)=[character(6)::'lower','upper','stride']
        character(:), allocatable :: json_path
        integer :: s,i,j,line,left,right,first,last,used,exp,u,scope,main
        character(65536) :: buffer
        character :: marker
        logical :: pretty

        issues=.false.
        items=>idx%items
        scopes=>idx%scopes
        context=>idx%context
        pretty=options%trees.and..not.options%compact.and..not.json
        if (json) json_path=quoted(path)
        u=1
        main=0
        exp=1
        line = 1
        used = 0
        i = 1
        left = 1
        do s = 1,size(stmt)-1
            first = stmt(s)+1
            last = stmt(s+1)
            do while (i <= lo(first))
                if (eol(i)) then
                    call skip_crlf(i)
                    line = line+1
                    ! A preceding continued statement may already have
                    ! consumed the start of this physical line.
                    left = max(left,i+1)
                end if
                i = i+1
            end do
            if (line>options%last) exit
            ! Preserve file-wide unit and expansion indices across skipped statements.
            if (json.and.u<=size(view%units)) then
                if (view%units(u)%first==s) then
                    if (view%units(u)%keyword==0) main=s
                    u=u+1
                end if
            end if
            if (line<options%first) then
                if (.not.reaches_selection()) then
                    if (json) then
                        do while(exp<=view%count)
                            if (view%expansions(exp)%statement>s) exit
                            exp=exp+1
                        end do
                    end if
                    if (.not.options%dependencies.or.options%unresolved) cycle
                    call idx%regions(s,regions,.true.)
                    call show_regions(.true.)
                    cycle
                end if
            end if
            if (options%features) then
                call show_features()
                cycle
            end if
            if (options%expressions) call idx%regions(s,regions,options%access)
            if (options%dependencies) then
                call show_regions()
                cycle
            end if
            if (json) then
                call record()
                cycle
            else if (options%expressions) then
                if (pretty.and.regions%count>0) then
                    print '(a,i0,2a)',path//':',line,': ',transfer(text(lo(first)+1:hi(last)),repeat(' ',hi(last)-lo(first)))
                end if
                call show_regions()
                cycle
            end if
            ! Keep intervening comments and disabled lines. A semicolon
            ! between two statements on one line goes with the second.
            right = size(text)
            if (options%first/=0) then
                left=lo(first)+1
                right=hi(last)
            else if (s < size(stmt)-1) then
                right = lo(last+1)
                do while (right > hi(last))
                    if (eol(right)) exit
                    right = right-1
                end do
            end if
            if (eol(right)) then
                if (text(right) == achar(10) .and. right > 1) then
                    if (text(right-1) == achar(13)) right = right-1
                end if
                right = right-1
            end if
            marker = items(s)%tag
            j = left
            do while (j <= right)
                if (eol(j)) then
                    call show_line(left,j-1,marker)
                    call skip_crlf(j)
                    left = j+1
                    marker = ' '
                end if
                j = j+1
            end do
            call show_line(left,right,marker)
            left = right+1
        end do
        if (used > 0) print '(a)',buffer(:used-1)
    contains
        subroutine show_features()
            integer :: k,t,id,row,col
            call collect_features(idx,s,features)
            do k=1,features%count
                id=features%items(k)%id
                t=features%items(k)%token
                if (options%profile%permits(id)) then
                    if (.not.options%inventory) cycle
                else
                    issues=.true.
                end if
                call idx%location(t,row,col)
                if (json) then
                    write(output_unit,'(a,i0,a,i0,a,i0,a)',advance='no') '{"path":'//json_path// &
                        ',"line":',row,',"column":',col,',"token":',t,',"span":'
                    call offsets(span(t,t))
                    write(output_unit,'(a)',advance='no') ','
                else
                    write(output_unit,'(a,i0,a,i0,a)',advance='no') path//':',row,':',col,': '
                end if
                call report_feature(json,options%profile,id)
            end do
        end subroutine

        logical function reaches_selection()
            integer :: p,number
            number=line
            p=lo(first)+1
            do while(p<=hi(last).and.number<options%first)
                if (eol(p)) then
                    call skip_crlf(p)
                    number=number+1
                end if
                p=p+1
            end do
            reaches_selection=number>=options%first
        end function

        subroutine show_line(a,b,tag)
            integer, intent(in) :: a,b
            character, intent(in) :: tag
            character(*), parameter :: separator = '│ '
            integer, parameter :: prefix = 1+len(separator)
            integer :: length,k
            ! Batch complete lines. The record terminator supplies the final LF.
            length = prefix+(b-a+1)+1
            if (used+length > len(buffer)) then
                if (used > 0) print '(a)',buffer(:used-1)
                used = 0
                if (length > len(buffer)) then
                    print '(3a)',tag,separator,transfer(text(a:b),repeat(' ',b-a+1))
                    return
                end if
            end if
            buffer(used+1:used+prefix) = tag//separator
            used = used+prefix
            do k = a,b
                used = used+1
                buffer(used:used) = text(k)
            end do
            used = used+1
            buffer(used:used) = achar(10)
        end subroutine

        logical function eol(k)
            integer, intent(in) :: k
            eol = text(k) == achar(10) .or. text(k) == achar(13)
        end function

        subroutine skip_crlf(k)
            integer, intent(inout) :: k
            if (text(k) == achar(13) .and. k < size(text)) then
                if (text(k+1) == achar(10)) k = k+1
            end if
        end subroutine

        subroutine offsets(range)
            type(span), intent(in) :: range
            write(output_unit,'(a,i0,a,i0,a)',advance='no') '[',view%source_lo(range%first),',',view%source_hi(range%last),']'
        end subroutine

        function token(t) result(word)
            integer, intent(in) :: t
            character(view%hi(t)-view%lo(t)) :: word
            word=transfer(view%text(view%lo(t)+1:view%hi(t)),word)
        end function

        function type_spelling(t) result(word)
            integer, intent(in) :: t
            character(context%hi(t)-context%lo(t)) :: word
            word=transfer(context%text(context%lo(t)+1:context%hi(t)),word)
        end function

        subroutine show_coshapes()
            integer :: i,j
            write(output_unit,'(a)',advance='no') ',"coshapes":['
            do i=1,regions%ncoshapes
                if (i>1) write(output_unit,'(a)',advance='no') ','
                associate(c=>regions%coshapes(i))
                    write(output_unit,'(a,i0,a,i0)',advance='no') '{"first":',c%tokens%first,',"last":',c%tokens%last
                    if (.not.c%complete) then
                        write(output_unit,'(a)',advance='no') ',"complete":false}'
                        cycle
                    end if
                    write(output_unit,'(a,i0,a)',advance='no') ',"complete":true,"corank":',c%corank, &
                        ',"deferred":'//trim(merge('true ','false',c%deferred))//',"bounds":['
                    do j=1,c%corank
                        if (j>1) write(output_unit,'(a)',advance='no') ','
                        associate(d=>c%bounds(j))
                            write(output_unit,'(a,i0)',advance='no') '{"dimension":',j
                            if (d%colon/=0) write(output_unit,'(a,i0)',advance='no') ',"colon":',d%colon
                            if (d%star/=0) write(output_unit,'(a,i0)',advance='no') ',"star":',d%star
                            if (d%lower%first/=0) write(output_unit,'(a,i0,a,i0,a)',advance='no') &
                                ',"lower":[',d%lower%first,',',d%lower%last,']'
                            if (d%upper%first/=0) write(output_unit,'(a,i0,a,i0,a)',advance='no') &
                                ',"upper":[',d%upper%first,',',d%upper%last,']'
                            write(output_unit,'(a)',advance='no') '}'
                        end associate
                    end do
                    write(output_unit,'(a)',advance='no') ']}'
                end associate
            end do
            write(output_unit,'(a)',advance='no') ']'
        end subroutine

        subroutine show_control()
            if (regions%image_control/=0) write(output_unit,'(a,i0)',advance='no') ',"image_control_token":',regions%image_control
            if (regions%all_images/=0) write(output_unit,'(a,i0)',advance='no') ',"all_images_token":',regions%all_images
        end subroutine

        subroutine show_regions(silent)
            logical, optional, intent(in) :: silent
            integer :: k,t,a
            character(:), allocatable :: title
            call idx%translate(s,current,shift)
            if (options%dependencies) then
                call idx%dependencies(s,regions,uses,cursor,track_writes=.not.options%unresolved)
                if (.not.present(silent)) call show_dependencies()
                return
            end if
            if (json.and.regions%ncoshapes>0) call show_coshapes()
            if (json) call show_control()
            if (json) write(output_unit,'(a)',advance='no') &
                ',"expression_coverage":"'//trim(regions%coverage)//'","expressions":['
            do k=1,regions%count
                associate(r=>regions%items(k)%tokens,role=>role_label(regions%items(k)%role))
                    a=regions%items(k)%associate_name
                    if (options%access) then
                        call idx%expression(s,regions%items(k),tree,facts,bindings,access,selectors)
                    else if (options%types) then
                        call idx%expression(s,regions%items(k),tree,facts,bindings)
                    else if (options%trees) then
                        call idx%parse(s, regions%items(k), tree)
                        call idx%bind(s, tree, binding_kinds)
                    end if
                    if (json) then
                        if (k>1) write(output_unit,'(a)',advance='no') ','
                        write(output_unit,'(a,i0,a,i0,a)',advance='no') '{"role":"'//trim(role)// &
                            '","first":',r%first,',"last":',r%last,',"span":'
                        call offsets(r)
                        if (options%grammar) call show_requirement(k)
                        if (regions%items(k)%data_set/=0) write(output_unit,'(a,i0)',advance='no') &
                            ',"data_set":',regions%items(k)%data_set
                        if (regions%items(k)%implied_index/=0) write(output_unit,'(a,i0)',advance='no') &
                            ',"implied_index":',regions%items(k)%implied_index
                        if (a/=0) write(output_unit,'(a,i0,a)',advance='no') ',"associate_token":',a, &
                            ',"associate_name":'//quoted(token(a))
                        write(output_unit,'(a)',advance='no') ',"tokens":['
                        do t=r%first,r%last
                            if (t>r%first) write(output_unit,'(a)',advance='no') ','
                            write(output_unit,'(a)',advance='no') quoted(token(t))
                        end do
                        write(output_unit,'(a)',advance='no') ']'
                        if (options%trees) call tree_record()
                        write(output_unit,'(a)',advance='no') '}'
                    else
                        title=trim(role)
                        if (a/=0) title=title//'['//token(a)//']'
                        if (pretty) then
                            write(output_unit,'(a)',advance='no') '  '//title
                        else
                            write(output_unit,'(a,i0,3a)',advance='no') path//':',line,': ',title,':'
                        end if
                        if (options%trees.and.tree%root/=0) then
                            call print_tree()
                        else
                            if (options%trees) write(output_unit,'(a)',advance='no') ' ['//trim(tree%status)//']'
                            do t=r%first,r%last
                                write(output_unit,'(2a)',advance='no') ' ',token(t)
                            end do
                        end if
                        write(output_unit,'()')
                    end if
                end associate
            end do
            if (json) then
                write(output_unit,'(a)',advance='no') ']'
            end if
        end subroutine

        integer function original(t) result(id)
            integer, intent(in) :: t
            id=t
            if (t/=0.and.allocated(joined%stmt)) id=mapping%original_token(t)
        end function

        subroutine identity(b)
            type(reference_binding), intent(in) :: b
            integer :: t
            t=original(b%declaration_token)
            if (t/=0) write(output_unit,'(a,i0)',advance='no') ',"declaration_token":',t
            if (b%object_owner/=0) write(output_unit,'(a,i0,a,i0,a)',advance='no') &
                ',"project_object":[',b%object_owner,',',b%object_slot,']'
            if (b%project_function/=0) write(output_unit,'(a,i0)',advance='no') ',"project_function":',b%project_function
            if (b%project_subroutine/=0) write(output_unit,'(a,i0)',advance='no') ',"project_subroutine":',b%project_subroutine
            if (b%local_function/=0) then
                t=original(scopes(b%local_function)%name)
                if (t/=0) write(output_unit,'(a,i0)',advance='no') ',"function_token":',t
            end if
            if (b%kind==intrinsic_binding) write(output_unit,'(a)',advance='no') ',"intrinsic":true'
        end subroutine

        subroutine show_dependencies()
            integer :: k,t,d,n,a
            character(:), allocatable :: label,reason
            logical :: gap
            gap=regions%coverage/='complete'.or..not.uses%parsed
            if (options%unresolved.and.uses%unresolved==0.and..not.gap) return
            d=uses%destination
            if (json) then
                write(output_unit,'(a,i0,a,i0,a)',advance='no') '{"path":'//json_path//',"statement":',s,',"line":',line, &
                    ',"kind":"'//trim(stmt_label(items(s)%kind))//'","expression_coverage":"'//trim(regions%coverage)//'"'
                if (.not.uses%parsed) write(output_unit,'(a)',advance='no') ',"parse_incomplete":true'
                call show_control()
                write(output_unit,'(a)',advance='no') ',"accesses":['
            else
                if (uses%count==0.and..not.gap) return
                write(output_unit,'(a,i0,a,i0,a)',advance='no') path//':',line,': #',s,':'
                if (regions%coverage/='complete') write(output_unit,'(a)',advance='no') ' ['//trim(regions%coverage)//']'
                if (.not.uses%parsed) write(output_unit,'(a)',advance='no') ' [parse_incomplete]'
                if (d>0.and..not.options%unresolved) &
                    write(output_unit,'(a)',advance='no') ' '//token(uses%items(d)%token-shift)//' <-'
            end if
            n=0
            do k=1,uses%count
                associate(x=>uses%items(k))
                    if (options%unresolved.and.x%reason==0) cycle
                    t=x%token-shift
                    label=trim(access_label(x%mode))
                    reason=trim(reason_label(x%reason))
                    if (json) then
                        if (n>0) write(output_unit,'(a)',advance='no') ','
                        write(output_unit,'(a,i0,a)',advance='no') '{"name":'//quoted(token(t))//',"token":',t, &
                            ',"access":"'//label//'","role":"'//trim(role_label(x%role))//'","span":'
                        call offsets(span(t,t))
                        call identity(x%binding)
                        if (x%image_token/=0) write(output_unit,'(a,i0)',advance='no') ',"image_token":',x%image_token-shift
                        a=original(x%alias)
                        if (a/=0) write(output_unit,'(a,i0)',advance='no') ',"associate_token":',a
                        a=original(x%index)
                        if (a/=0) write(output_unit,'(a,i0)',advance='no') ',"index_token":',a
                        if (x%previous/=0) write(output_unit,'(a,i0)',advance='no') ',"previous_write":',x%previous
                        if (reason/='') write(output_unit,'(a)',advance='no') ',"reason":"'//reason//'"'
                        write(output_unit,'(a)',advance='no') '}'
                    else
                        if (d>0.and..not.options%unresolved) then
                            if (k==d) then
                                if (reason/='') write(output_unit,'(a)',advance='no') ' [target:'//reason//']'
                                cycle
                            end if
                            label=trim(dependency_kind(x))
                        end if
                        write(output_unit,'(a)',advance='no') ' '//label//':'//token(t)
                        if (x%previous/=0) write(output_unit,'(a,i0)',advance='no') '@#',x%previous
                        if (reason/='') write(output_unit,'(a)',advance='no') '['//reason//']'
                    end if
                    n=n+1
                end associate
            end do
            if (.not.json) then
                if (d>0.and.n==0.and..not.options%unresolved) write(output_unit,'(a)',advance='no') ' (no named inputs)'
                write(output_unit,'()')
                return
            end if
            write(output_unit,'(a)',advance='no') ']'
            if (.not.options%unresolved.and.d>0) then
                write(output_unit,'(a)',advance='no') ',"dependencies":['
                n=0
                do k=1,uses%count
                    if (k==d.or.uses%items(k)%mode==write_value) cycle
                    if (n>0) write(output_unit,'(a)',advance='no') ','
                    write(output_unit,'(a,i0,a,i0,a)',advance='no') '{"from":',uses%items(k)%token-shift, &
                        ',"to":',uses%items(d)%token-shift,',"kind":"'//trim(dependency_kind(uses%items(k)))//'"}'
                    n=n+1
                end do
                write(output_unit,'(a)',advance='no') ']'
            end if
            print '(a)', '}'
        end subroutine

        function binding(i) result(label)
            integer, intent(in) :: i
            character(10) :: label
            integer :: kind
            if (options%types) then
                kind = bindings(i)%kind
            else
                kind = binding_kinds(i)
            end if
            select case (kind)
            case (intrinsic_binding)
                label='intrinsic'
            case (data_binding)
                label='data'
            case (procedure_binding)
                label='procedure'
            case default
                label='unresolved'
            end select
        end function

        subroutine show_access(id)
            integer, intent(in) :: id
            integer :: t
            character(:), allocatable :: label
            label=trim(access_label(access(id)))
            if (.not.json) then
                write(output_unit,'(a)',advance='no') ' ['//label//']'
                return
            end if
            write(output_unit,'(a)',advance='no') ',"access":"'//label//'","span":'
            t=tree%nodes(id)%token-shift
            call offsets(span(t,t))
            call identity(bindings(access_part(tree,id)))
            t=image_token(tree,id)
            if (t/=0) write(output_unit,'(a,i0)',advance='no') ',"image_token":',t-shift
        end subroutine

        subroutine show_type(id)
            integer, intent(in) :: id
            integer :: alias
            character(12) :: rank
            character(:), allocatable :: label
            if (options%access.and.tree%nodes(id)%kind==name_node) then
                if (bindings(id)%kind/=complex_part_binding.and.bindings(id)%kind/=type_parameter_binding) &
                    call show_access(id)
            end if
            select case(tree%nodes(id)%kind)
            case (triplet_node,absent_node,image_node,stat_node,team_node,team_number_node,notify_node, &
                  multiple_node,multiple_triplet_node)
                return
            end select
            if (tree%nodes(id)%kind==name_node.and.tree%nodes(id)%parent/=0) then
                if (tree%nodes(tree%nodes(id)%parent)%kind==type_spec_node) return
            end if
            associate(f=>facts(id))
                label=trim(type_label(f%category))
                if (json) then
                    alias=original(f%index_token)
                    if (alias/=0) write(output_unit,'(a,i0)',advance='no') ',"index_token":',alias
                    alias=f%associate_token
                    if (alias/=0.and.allocated(joined%stmt)) alias=mapping%original_token(alias)
                    if (alias/=0) write(output_unit,'(a,i0)',advance='no') ',"associate_token":',alias
                    write(output_unit,'(a)',advance='no') ',"type":{"category":"'//label//'"'
                    if (f%type_name/=0) write(output_unit,'(a)',advance='no') ',"name":'//quoted(type_spelling(f%type_name))
                    if (f%type_name==0.and.f%project_definition/=0) write(output_unit,'(a)',advance='no') &
                        ',"name":'//quoted(lookup%type_name(f%project_definition))
                    if (f%kind/='') write(output_unit,'(a)',advance='no') ',"kind":'//quoted(trim(f%kind))
                    if (f%rank>=0) write(output_unit,'(a,i0)',advance='no') ',"rank":',f%rank
                    write(output_unit,'(a)',advance='no') '}'
                else
                    if (f%category==derived.and.f%type_name/=0) then
                        label='type('//type_spelling(f%type_name)//')'
                    else if (f%project_definition/=0) then
                        label='type('//lookup%type_name(f%project_definition)//')'
                    else if (f%category/=unknown.and.f%kind/='default') then
                        if (f%kind=='') then
                            label=label//'(?)'
                        else
                            label=label//'('//trim(f%kind)//')'
                        end if
                    end if
                    if (tree%nodes(id)%kind==implied_do_node) then
                        label=label//' sequence'
                    else if (f%rank>0) then
                        write(rank,'(i0)') f%rank
                        label=label//' rank='//trim(rank)
                    else if (f%rank<0.and.f%category/=unknown.and.tree%nodes(id)%kind/=type_spec_node) then
                        label=label//' rank=?'
                    end if
                    if (f%index_token/=0.and.tree%nodes(id)%kind==name_node) label=label//' [index]'
                    if (f%associate_token/=0) label=label//' [associate]'
                    write(output_unit,'(a)',advance='no') ' : '//label
                end if
            end associate
        end subroutine

        ! Walk parent links instead of recursing down long left-associative chains.
        subroutine print_tree()
            ! Switch to compact subtrees past this depth to bound output
            ! for very long left-associative expressions.
            integer, parameter :: levels=64
            integer :: i,t,depth,ends(0:levels)
            character(6*levels) :: prefix
            character(10) :: arm
            logical :: branches
            i=tree%root
            depth=0
            ends(0)=0
            if (.not.pretty) write(output_unit,'(a)',advance='no') ' '
            do
                associate(n=>tree%nodes(i))
                    branches=pretty.and.depth<levels
                    if (branches) then
                        arm=merge('├── ','└── ',n%next/=0)
                        if (options%ascii) arm=merge('|-- ','`-- ',n%next/=0)
                        write(output_unit,'(/,4a)',advance='no') '  ',prefix(:ends(depth)),trim(arm),' '
                    end if
                    if (n%slot/=0) write(output_unit,'(a)',advance='no') trim(slots(n%slot))//'='
                    select case(n%kind)
                    case (name_node,literal_node,absent_node)
                        do t=n%first,n%last
                            write(output_unit,'(a)',advance='no') token(t-shift)
                        end do
                        if (options%types) call show_type(i)
                    case default
                        write(output_unit,'(a)',advance='no') trim(node_label(n%kind))
                        select case(n%kind)
                        case (keyword_node,control_node,defined_unary,defined_binary)
                            write(output_unit,'(a)',advance='no') '['//token(n%token-shift)//']'
                        case (reference_node)
                            if (binding(i)/='unresolved') write(output_unit,'(a)',advance='no') '['//trim(binding(i))//']'
                        end select
                        if (options%types) call show_type(i)
                        if (.not.branches.or.depth==levels-1) write(output_unit,'(a)',advance='no') '('
                        if (n%child/=0) then
                            if (branches) then
                                t=ends(depth)
                                if (n%next==0) then
                                    prefix(t+1:t+4)='    '
                                    ends(depth+1)=t+4
                                else if (options%ascii) then
                                    prefix(t+1:t+4)='|   '
                                    ends(depth+1)=t+4
                                else
                                    prefix(t+1:t+6)='│   '
                                    ends(depth+1)=t+6
                                end if
                            end if
                            depth=depth+1
                            i=n%child
                            cycle
                        end if
                        if (.not.branches.or.depth==levels-1) write(output_unit,'(a)',advance='no') ')'
                    end select
                end associate
                do while(tree%nodes(i)%next==0)
                    i=tree%nodes(i)%parent
                    if (i==0) return
                    depth=depth-1
                    if (.not.pretty.or.depth>=levels-1) write(output_unit,'(a)',advance='no') ')'
                end do
                i=tree%nodes(i)%next
                if (.not.pretty.or.depth>=levels) write(output_unit,'(a)',advance='no') ', '
            end do
        end subroutine

        function part_text(part) result(value)
            type(spelling_part), intent(in) :: part
            character(part%last-part%first+1) :: value
            integer :: a
            a=context%lo(part%token)
            value=transfer(context%text(a+part%first:a+part%last),value)
        end function

        subroutine literal_record(t)
            integer, intent(in) :: t
            type(lexical_form) :: form
            call idx%lexical(t,form)
            write(output_unit,'(a,i0)',advance='no') ',"rule":',form%rule
            if (form%constraint/=0) write(output_unit,'(a,i0)',advance='no') ',"constraint":',form%constraint
            if (form%extension) write(output_unit,'(a)',advance='no') ',"extension":true'
            if (form%radix/=0) write(output_unit,'(a,i0)',advance='no') ',"radix":',form%radix
            if (form%kind_param%token/=0) write(output_unit,'(a)',advance='no') &
                ',"kind_param":'//quoted(part_text(form%kind_param))
            if (form%exponent%token/=0) write(output_unit,'(a)',advance='no') &
                ',"exponent_letter":'//quoted(part_text(form%exponent_letter))//',"exponent":'//quoted(part_text(form%exponent))
        end subroutine

        subroutine tree_record()
            integer :: i,c,rule
            write(output_unit,'(a)',advance='no') ',"parse":"'//trim(tree%status)//'"'
            if (tree%root==0) return
            write(output_unit,'(a,i0,a)',advance='no') ',"tree":{"root":',tree%root,',"nodes":['
            do i=1,tree%count
                associate(n=>tree%nodes(i))
                    if (i>1) write(output_unit,'(a)',advance='no') ','
                    write(output_unit,'(a,i0,a,i0,a,i0)',advance='no') '{"kind":"'//trim(node_label(n%kind))// &
                        '","first":',n%first-shift,',"last":',n%last-shift,',"token":',n%token-shift
                    if (n%kind==reference_node) write(output_unit,'(a)',advance='no') ',"binding":"'//trim(binding(i))//'"'
                    if (n%kind==literal_node) call literal_record(n%first)
                    rule=n%rule()
                    if (options%types.and.n%kind==name_node) then
                        if (bindings(i)%kind==complex_part_binding) rule=915
                        if (bindings(i)%kind==type_parameter_binding) rule=916
                    end if
                    if (rule/=0) write(output_unit,'(a,i0)',advance='no') ',"rule":',rule
                    if (options%types) call show_type(i)
                    if (n%slot/=0) write(output_unit,'(a)',advance='no') ',"slot":"'//trim(slots(n%slot))//'"'
                    c=n%child
                    write(output_unit,'(a)',advance='no') ',"children":['
                    do while(c/=0)
                        if (c/=n%child) write(output_unit,'(a)',advance='no') ','
                        write(output_unit,'(i0)',advance='no') c
                        c=tree%nodes(c)%next
                    end do
                    write(output_unit,'(a)',advance='no') ']}'
                end associate
            end do
            write(output_unit,'(a)',advance='no') ']}'
        end subroutine

        ! Expose the declarator and the semantic range of its shape,
        ! including shared DIMENSION attributes and expanded bounds.
        subroutine entity_identity(k)
            integer, intent(in) :: k
            integer :: owner,slot,opening,delta,t
            type(span) :: shape
            type(coshape_spec) :: coshape
            call idx%declarator(s,k,t,shape,primary=.true.,coshape=coshape)
            write(output_unit,'(a,i0)',advance='no') ',"token":',t
            if (shape%first>0.and.shape%last>shape%first) write(output_unit,'(a,i0,a,i0,a)',advance='no') &
                ',"shape_tokens":[',shape%first,',',shape%last,']'
            if (coshape%complete) write(output_unit,'(a,i0,a,i0,a,i0)',advance='no') &
                ',"coshape_tokens":[',coshape%tokens%first,',',coshape%tokens%last,'],"corank":',coshape%corank
            if (.not.present(lookup)) return
            opening=s
            delta=0
            if (allocated(joined%stmt)) call mapping%translate(s,opening,delta)
            if (opening==0) return
            call lookup%local_object(context,scopes(opening)%scope,opening,t+delta,owner,slot)
            if (owner/=0) write(output_unit,'(a,i0,a,i0,a)',advance='no') ',"project_object":[',owner,',',slot,']'
        end subroutine

        subroutine number(key,n)
            character(*), intent(in) :: key
            integer, intent(in) :: n
            if (n/=0) write(output_unit,'(a,i0)',advance='no') ',"'//key//'":',n
        end subroutine

        subroutine show_requirement(k)
            integer, intent(in) :: k
            type(expression_requirement) :: e
            call idx%requirement(s,regions%items(k),e)
            if (e%rule==0) return
            write(output_unit,'(a,i0)',advance='no') ',"requires":{"rule":',e%rule
            if (e%category/='') write(output_unit,'(a)',advance='no') ',"category":"'//trim(e%category)//'"'
            if (e%rank/='') write(output_unit,'(a)',advance='no') ',"rank":"'//trim(e%rank)//'"'
            if (e%variable) write(output_unit,'(a)',advance='no') ',"variable":true'
            if (e%constant) write(output_unit,'(a)',advance='no') ',"constant":true'
            if (e%default_kind) write(output_unit,'(a)',advance='no') ',"default_kind":true'
            if (options%types.and.tree%root>0) write(output_unit,'(a)',advance='no') &
                ',"type_check":"'//trim(e%compare(facts(tree%root)))//'"'
            write(output_unit,'(a)',advance='no') '}'
        end subroutine

        subroutine show_grammar()
            type(statement_form) :: f
            integer :: k
            call idx%form(s,f)
            if (f%rule/=0.or.f%link%opening/=0) then
                write(output_unit,'(a)',advance='no') ',"grammar":{"parts":['
                do k=1,f%count
                    if (k>1) write(output_unit,'(a)',advance='no') ','
                    associate(part=>f%parts(k))
                        write(output_unit,'(a)',advance='no') '{"role":"'//trim(part%role)//'"'
                        call number('rule',part%rule)
                        call field('tokens',part%tokens)
                        call field('value',part%value)
                        write(output_unit,'(a)',advance='no') '}'
                    end associate
                end do
                write(output_unit,'(a)',advance='no') ']'
                if (f%rule/=0) write(output_unit,'(a)',advance='no') ',"complete":'//trim(merge('true ','false',f%complete))
                call number('rule',f%rule)
                call number('opening',original_scope(f%link%opening))
                call number('closing',f%link%closing)
                call number('name_token',f%link%name)
                call number('end_name_token',f%link%end_name)
                call number('target',f%link%target)
                if (.not.f%link%matches) write(output_unit,'(a)',advance='no') ',"matches":false'
                write(output_unit,'(a)',advance='no') '}'
            end if
            if (main==s.and.items(s)%opens) then
                call show_parts(items(s)%scope,'implicit_program_parts')
            else if (main==s) then
                call show_parts(items(s)%scope,'scope_parts')
            end if
            call show_parts(s,'scope_parts')
        end subroutine

        subroutine show_parts(opening,key)
            integer, intent(in) :: opening
            character(*), intent(in) :: key
            type(scope_parts) :: layout
            if (items(opening)%closing==0) return
            call idx%parts(opening,layout)
            if (layout%opening==0) return
            write(output_unit,'(a)',advance='no') ',"'//key//'":{"complete":'//trim(merge('true ','false',layout%complete))
            if (layout%ambiguous) write(output_unit,'(a)',advance='no') ',"ambiguous":true'
            call field('specification',layout%specification)
            call field('implicit_part',layout%implicit_part)
            call field('execution',layout%execution)
            call field('subprograms',layout%subprograms)
            call field('components',layout%components)
            call field('bindings',layout%bindings)
            call field('interfaces',layout%interfaces)
            call number('contains_token',layout%contains_token)
            call number('subprogram_rule',layout%subprogram_rule)
            write(output_unit,'(a)',advance='no') '}'
        end subroutine

        integer function original_scope(n)
            integer, intent(in) :: n
            original_scope=n
            if (n>=size(stmt)) original_scope=-main
        end function

        subroutine show_shape(k)
            integer, intent(in) :: k
            type(array_spec) :: spec
            integer :: j
            call idx%shape(s,k,spec)
            if (spec%tokens%first==0) return
            write(output_unit,'(a)',advance='no') ',"shape":{"complete":'//trim(merge('true ','false',spec%complete))
            call field('tokens',spec%tokens)
            call number('rule',spec%rule)
            call number('vector_rule',spec%vector_rule)
            write(output_unit,'(a)',advance='no') ',"dimensions":['
            if (spec%complete) then
                do j=1,size(spec%dims)
                    if (j>1) write(output_unit,'(a)',advance='no') ','
                    associate(d=>spec%dims(j))
                        write(output_unit,'(a,i0)',advance='no') '{"rule":',d%rule
                        call field('lower',d%lower)
                        call field('upper',d%upper)
                        call number('colon',d%colon)
                        call number('star',d%star)
                        write(output_unit,'(a)',advance='no') '}'
                    end associate
                end do
            end if
            write(output_unit,'(a)',advance='no') ']}'
        end subroutine

        subroutine show_header()
            type(header_spec) :: h
            call idx%header(s,h)
            if (h%rule==0) return
            write(output_unit,'(a,i0,a)',advance='no') ',"header":{"rule":',h%rule, &
                ',"complete":'//trim(merge('true ','false',h%complete))
            if (h%candidate) write(output_unit,'(a)',advance='no') ',"candidate":true'
            if (h%elemental) write(output_unit,'(a)',advance='no') ',"elemental":true'
            if (h%name/=0) write(output_unit,'(a,i0)',advance='no') ',"name_token":',h%name
            if (h%result_name/=0) write(output_unit,'(a,i0)',advance='no') ',"result_token":',h%result_name
            if (h%ancestor/=0) write(output_unit,'(a,i0)',advance='no') ',"ancestor_token":',h%ancestor
            if (h%parent/=0) write(output_unit,'(a,i0)',advance='no') ',"parent_token":',h%parent
            call field('prefix',h%prefix)
            call field('result_type',h%result_type)
            call field('arguments',h%arguments)
            call field('binding',h%binding)
            call field('bind_name',h%bind_name)
            call field('generic',h%generic)
            call field('body',h%body)
            write(output_unit,'(a)',advance='no') '}'
        end subroutine

        subroutine show_format()
            type(format_spec) :: f
            integer :: k
            call idx%format(s,f)
            write(output_unit,'(a)',advance='no') ',"format":{"complete":'//trim(merge('true ','false',f%complete))
            if (.not.f%complete) then
                write(output_unit,'(a,i0,a)',advance='no') ',"error":',f%error,'}'
                return
            end if
            write(output_unit,'(a,i0,a)',advance='no') ',"text":'//quoted(f%text)//',"first_token":',f%first_token,',"starts":['
            do k=1,size(f%starts)
                if (k>1) write(output_unit,'(a)',advance='no') ','
                write(output_unit,'(i0)',advance='no') f%starts(k)
            end do
            write(output_unit,'(a)',advance='no') '],"items":['
            do k=1,f%count
                if (k>1) write(output_unit,'(a)',advance='no') ','
                associate(d=>f%items(k))
                    write(output_unit,'(a,i0,a,i0,a,i0,a,i0,a)',advance='no') '{"code":"'//trim(d%code)// &
                        '","rule":',d%rule,',"parent":',d%parent,',"chars":[',d%chars%first,',',d%chars%last,']'
                    call field('repeat',d%repeat)
                    call field('width',d%width)
                    call field('digits',d%digits)
                    call field('exponent',d%exponent)
                    call field('parameter',d%parameter)
                    call field('string',d%string)
                    call field('values',d%values)
                    write(output_unit,'(a)',advance='no') '}'
                end associate
            end do
            write(output_unit,'(a)',advance='no') ']}'
        end subroutine

        subroutine field(key,r)
            character(*), intent(in) :: key
            type(span), intent(in) :: r
            if (r%first/=0) write(output_unit,'(a,i0,a,i0,a)',advance='no') ',"'//key//'":[',r%first,',',r%last,']'
        end subroutine

        subroutine record()
            integer :: t,k,start
            associate(item => items(s))
                ! Negative scope ids point to the first statement of a
                ! headerless main, even if that statement opens a scope.
                scope=item%scope
                if (scope>=size(stmt)) scope=-main
                write(output_unit,'(a,i0,a,i0,a,i0,a)',advance='no') &
                    '{"path":'//json_path//',"statement":',s,',"line":',line,',"scope":',scope, &
                    ',"tag":"'//item%tag//'","kind":"'//trim(stmt_label(item%kind))//'","span":'
                write(output_unit,'(a,i0,a,i0,a)',advance='no') '[',lo(first),',',hi(last),']'
                if (item%parent/=item%scope) write(output_unit,'(a,i0)',advance='no') ',"construct":',item%parent
                if (item%kind == stmt_format) call show_format()
                if (options%grammar) call show_grammar()
                select case(item%kind)
                case (stmt_program, stmt_module, stmt_submodule, stmt_interface, stmt_procedure, stmt_function, &
                      stmt_subroutine, stmt_entry, stmt_assignment)
                    call show_header()
                end select
                if (item%action>0) then
                    write(output_unit,'(a,i0)',advance='no') ',"action":"'//trim(stmt_label(item%action_kind))// &
                        '","action_token":',item%action
                end if
                if (main==s) write(output_unit,'(a,i0,a)',advance='no') &
                    ',"implicit_program":{"closing":',items(item%scope)%closing,'}'
                start=exp
                do while(exp<=view%count)
                    associate(site=>view%expansions(exp))
                        if (site%statement/=s) exit
                        if (start==exp) write(output_unit,'(a)',advance='no') ',"expansions":['
                        if (start/=exp) write(output_unit,'(a)',advance='no') ','
                        write(output_unit,'(a,i0,a,i0,a)',advance='no') '{"span":[',site%left,',',site%right,'],'
                        if (site%opaque) write(output_unit,'(a)',advance='no') '"opaque":true,'
                        write(output_unit,'(a)',advance='no') '"tokens":['
                        do t=site%first,site%last
                            if (t>site%first) write(output_unit,'(a)',advance='no') ','
                            write(output_unit,'(a)',advance='no') quoted(token(t))
                        end do
                        write(output_unit,'(a)',advance='no') ']}'
                    end associate
                    exp=exp+1
                end do
                if (exp>start) write(output_unit,'(a)',advance='no') ']'
                t = item%name
                if (t > 0) then
                    if (view%hash(t) /= 0) write(output_unit,'(a)',advance='no') ',"name":'//quoted(token(t))
                end if
                if (item%closing > 0) write(output_unit,'(a,i0)',advance='no') ',"closing":',item%closing
                if (allocated(item%decl)) then
                  associate(d=>item%decl)
                    write(output_unit,'(a)',advance='no') ',"type":'
                    call offsets(d%spec)
                    write(output_unit,'(a)',advance='no') ',"attributes":['
                    do k = 1,size(d%attributes)
                        if (k > 1) write(output_unit,'(a)',advance='no') ','
                        call offsets(d%attributes(k)%span)
                    end do
                    write(output_unit,'(a)',advance='no') '],"entities":['
                    do k = 1,size(d%entities)
                        if (k > 1) write(output_unit,'(a)',advance='no') ','
                        t = d%entities(k)%tokens%first
                        write(output_unit,'(a)',advance='no') '{"name":'//quoted(token(t))//',"span":'
                        call offsets(d%entities(k)%tokens)
                        if (options%access) call entity_identity(k)
                        if (options%grammar) call show_shape(k)
                        if (d%entities(k)%initialization%first > 0) then
                            write(output_unit,'(a)',advance='no') ',"initialization":'
                            call offsets(d%entities(k)%initialization)
                        end if
                        write(output_unit,'(a)',advance='no') '}'
                    end do
                    write(output_unit,'(a)',advance='no') ']'
                  end associate
                end if
            end associate
            if (options%expressions) call show_regions()
            print '(a)', '}'
        end subroutine
    end subroutine
end module
