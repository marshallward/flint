! A caller can retain a previously projected map across a source refresh.
! Check the consumer boundaries independently of the CLI's fresh projection.
program consumers
    use frontend, only: source_file, token_view, analysis_request, analyze_buffer, logical_tokens
    use preprocessing, only: options
    use project, only: project_file, project_unit, unit_model, summarize, collect_project, file_bindings
    use binding_maps, only: binding_map
    use formatting, only: policy, commas, addition, propose_spacing
    use format_diagnostics, only: diagnose, diagnostic_batch
    use source_edits, only: edit_batch
    implicit none
    character(*), parameter :: proc='subroutine run; real, external::f,g; print *, f(1,2)+1+2; end'
    character(*), parameter :: data='subroutine run; real f(2,2)        ; print *, f(1,2)+1+2; end'
    type(source_file), target :: src
    type(binding_map) :: map
    type(policy) :: style
    logical :: ok
    style%enabled=.false.
    style%enabled([commas,addition])=.true.
    call load(proc)
    call link()
    call check(.true.,1)
    call load(data)
    call check(.false.,0)
    call link()
    call check(.true.,0)
    call load(proc)
    call check(.false.,0)
    call load('! no sites')
    call link()
    call check(.true.,0)
    call load(proc)
    call check(.false.,0)
    map=binding_map(answers=null())
    call check(.true.,1)
contains
    subroutine load(code)
        character(*), intent(in) :: code
        type(options) :: config
        src%text=transfer(code,[' '])
        call analyze_buffer('memory',config,analysis_request(semantic=.true.),src,ok)
        if (.not.ok) error stop 'Cannot refresh source'
    end subroutine

    subroutine link()
        type(project_file), target :: files(1)
        type(unit_model), target :: external
        type(project_unit), allocatable :: units(:)
        call summarize(src%index%view,files(1),ok,operands=.true.)
        if (.not.ok) error stop 'Cannot summarize source'
        call collect_project(files,external,units,ok,bindings_only=.true.)
        if (.not.ok) error stop 'Cannot link source'
        call file_bindings(units,1,src%index%view,map,ok)
        if (.not.ok) error stop 'Cannot project source'
    end subroutine

    subroutine check(valid,count)
        logical, intent(in) :: valid
        integer, intent(in) :: count
        type(token_view) :: tokens
        type(edit_batch) :: changes
        type(diagnostic_batch) :: report
        call logical_tokens(src%text,src%index,tokens)
        call propose_spacing(style,tokens,src%index,map,changes,ok)
        if ((ok.neqv.valid).or.changes%count/=count) error stop 'Wrong spacing projection'
        associate(idx=>src%index)
            call diagnose(style,src%text,tokens%lo,tokens%source_hi,tokens%stmt,idx%ends(:idx%lexemes), &
                          idx%kinds(:idx%lexemes),idx%view,map,report,ok)
        end associate
        if (ok.neqv.valid) error stop 'Wrong diagnostic projection'
    end subroutine
end program
