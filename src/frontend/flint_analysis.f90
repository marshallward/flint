! A linked project owns summaries. Clients can reload each source or
! retain individual semantic views across the link step.
module flint_analysis
    use frontend, only: source_file, analysis_request, analyze_file, analyze_buffer, logical_tokens, token_view
    use preprocessing, only: options, header_cache
    use inclusion, only: compose_includes, include_policy, primary_map
    use semantic_views, only: semantic_source
    use documentation, only: document, doc_issue, extract
    use project, only: project_file, project_unit, unit_model, project_lookup, project_map
    use project, only: summarize, collect_project, file_bindings
    use syntax, only: statement
    use binding_maps, only: binding_map
    use formatting, only: policy, propose_spacing, commas, indentation, addition
    use format_rules, only: continuation_indent, split_statements, intrinsic_case, identifier_case
    use format_layout, only: propose_layout
    use physical_layout, only: physical_edits
    use format_diagnostics, only: diagnose, diagnostic_batch
    use source_edits, only: edit_batch
    use line_checks, only: check_lines, protected_lines
    implicit none
    private
    public :: analysis_file, analysis_request, options, document, read_document, format_plan, policy, format_request
    public :: analysis_set, doc_issue, header_cache, project_lookup

    type analysis_file
        type(source_file) :: source
        type(semantic_source) :: joined
        type(primary_map) :: mapping
    contains
        procedure :: load
        procedure :: load_string
        procedure :: tokens
        procedure :: select_view
        procedure :: documentation => get_document
        procedure :: prepare_format
        procedure :: check_format
        procedure :: spacing_edits
        procedure :: take_snapshot
        procedure :: release_tokens
    end type

    type format_plan
        logical, allocatable :: protected(:)
        type(diagnostic_batch) :: report
        type(edit_batch) :: changes
        character(:), allocatable :: failure
    end type

    ! Keep the owner TARGET: project units borrow the summary records.
    type analysis_set
        private
        type(project_file), allocatable :: summaries(:)
        type(unit_model) :: external
        type(project_unit), allocatable :: units(:)
        logical :: bindings_linked = .false.
        type(project_lookup), allocatable, public :: imports
    contains
        procedure :: reserve
        procedure :: capture
        procedure :: link
        procedure :: select_file
    end type
contains
    subroutine load(self, path, ok, config, request, snapshot, includes)
        class(analysis_file), intent(out) :: self
        character(*), intent(in) :: path
        logical, intent(out) :: ok
        type(options), optional, target, intent(in) :: config
        type(analysis_request), optional, intent(in) :: request
        character, allocatable, optional, intent(inout) :: snapshot(:)
        class(include_policy), optional, intent(in) :: includes
        type(analysis_request) :: req
        type(options), target :: defaults
        type(options), pointer :: settings

        settings => defaults
        if (present(config)) settings => config
        req = analysis_request(semantic=.true., capture_headers=.true.)
        if (present(request)) req = request
        if (present(includes)) req%capture_headers = .true.
        if (present(snapshot)) then
            ok = allocated(snapshot)
            if (.not. ok) return
            call move_alloc(snapshot, self%source%text)
            call analyze_buffer(path, settings, req, self%source, ok)
        else
            call analyze_file(path, settings, req, self%source, ok)
        end if
        if (ok .and. present(includes)) &
            call compose_includes(path, self%source, settings, includes, self%joined, ok, mapping=self%mapping)
    end subroutine load

    ! A scalar string stays with the caller. The snapshot argument of load
    ! transfers ownership of the byte array instead.
    subroutine load_string(self, path, bytes, ok, config, request, includes)
        class(analysis_file), intent(out) :: self
        character(*), intent(in) :: path, bytes
        logical, intent(out) :: ok
        type(options), optional, intent(in) :: config
        type(analysis_request), optional, intent(in) :: request
        class(include_policy), optional, intent(in) :: includes
        character, allocatable :: snapshot(:)

        snapshot = transfer(bytes, ' ', len(bytes))
        call self%load(path, ok, config, request, snapshot, includes)
    end subroutine load_string

    subroutine tokens(self, v)
        class(analysis_file), target, intent(in) :: self
        type(token_view), intent(out) :: v
        if (.not. allocated(self%source%index%ends)) error stop 'flint_analysis: token tables required'
        call logical_tokens(self%source%text, self%source%index, v)
    end subroutine tokens

    subroutine take_snapshot(self, bytes)
        class(analysis_file), intent(inout) :: self
        character, allocatable, intent(out) :: bytes(:)
        call move_alloc(self%source%text, bytes)
    end subroutine take_snapshot

    ! Drop the scanner and logical-token storage before retaining a file
    ! for semantic inquiries. Raw bytes and the expanded view stay intact.
    ! Invalidates token views; reload before formatting or extracting docs.
    subroutine release_tokens(self)
        class(analysis_file), intent(inout) :: self
        associate(idx => self%source%index)
            if (.not. allocated(idx%view%stmt)) error stop 'flint_analysis: semantic view required'
            if (.not. allocated(idx%ends)) return
            deallocate(idx%ends, idx%kinds, idx%lo, idx%hi, idx%hash, idx%stmt, idx%candidate)
            if (allocated(idx%units)) deallocate(idx%units)
            if (allocated(idx%joined%text)) deallocate(idx%joined%text)
            if (allocated(idx%joined%source_lo)) deallocate(idx%joined%source_lo)
            if (allocated(idx%joined%source_hi)) deallocate(idx%joined%source_hi)
            idx%tokens = 0
            idx%statements = 0
            idx%lexemes = 0
            idx%unit_headers = 0
        end associate
    end subroutine release_tokens

    subroutine read_document(path, doc, ok, config)
        character(*), intent(in) :: path
        type(document), intent(out) :: doc
        logical, intent(out) :: ok
        type(options), optional, intent(in) :: config
        type(analysis_file) :: file
        call file%load(path, ok, config)
        if (ok) call file%documentation(doc, ok)
    end subroutine read_document

    subroutine get_document(self, doc, ok)
        class(analysis_file), intent(in) :: self
        type(document), intent(out) :: doc
        logical, intent(out) :: ok
        ok = .false.
        if (.not. allocated(self%source%index%view%stmt)) return
        if (.not. allocated(self%source%index%ends)) return
        associate(idx => self%source%index)
            call extract(idx%view, self%source%history, idx%ends(:idx%lexemes), idx%kinds(:idx%lexemes), doc, ok)
        end associate
    end subroutine get_document

    subroutine reserve(self, n)
        class(analysis_set), intent(out) :: self
        integer, intent(in) :: n
        allocate(self%summaries(n))
    end subroutine reserve

    subroutine capture(self, i, file, ok, types, operands, statements, dependency_path, references)
        class(analysis_set), intent(inout) :: self
        integer, intent(in) :: i
        type(analysis_file), intent(in) :: file
        logical, intent(out) :: ok
        logical, intent(in) :: types, operands
        type(statement), allocatable, optional, intent(out) :: statements(:)
        character(*), optional, intent(in) :: dependency_path
        logical, optional, intent(in) :: references
        type(project_map) :: map
        ! Linked units borrow the summaries. Replacing a slot would leave
        ! the reader pointing into the previous declaration tables.
        ok = .false.
        if (.not. allocated(self%summaries)) return
        if (i < 1 .or. i > size(self%summaries)) return
        if (self%bindings_linked .or. allocated(self%imports)) return
        if (.not. allocated(file%source%index%view%stmt)) return
        if (present(dependency_path)) then
            if (.not.types.or.len_trim(dependency_path)==0) return
        end if
        if (present(statements)) then
            if (.not. types .or. allocated(file%joined%stmt)) return
            call summarize(file%source%index%view, self%summaries(i), ok, map, types=.true., declarations_only=.true.)
            if (ok) call move_alloc(map%st, statements)
        else if (.not.types) then
            call summarize(file%source%index%view, self%summaries(i), ok, history=file%source%history, operands=operands)
        else if (allocated(file%joined%stmt)) then
            call summarize(file%joined, self%summaries(i), ok, types=.true., declarations_only=.true.,references=references)
        else
            call summarize(file%source%index%view, self%summaries(i), ok, types=.true., declarations_only=.true., &
                           references=references)
        end if
        if (ok.and.present(dependency_path)) self%summaries(i)%dependency_path=dependency_path
    end subroutine capture

    subroutine link(self, types, ok)
        class(analysis_set), target, intent(inout) :: self
        logical, intent(in) :: types
        logical, intent(out) :: ok
        ok = .false.
        if (.not. allocated(self%summaries)) return
        if (self%bindings_linked .or. allocated(self%imports)) return
        if (types) then
            allocate(self%imports)
            call self%imports%link(self%summaries, self%external, ok)
            if (.not. ok) deallocate(self%imports)
        else
            call collect_project(self%summaries, self%external, self%units, ok, bindings_only=.true.)
            self%bindings_linked = ok
        end if
    end subroutine link

    subroutine select_file(self, i, file, ok)
        class(analysis_set), intent(inout) :: self
        integer, intent(in) :: i
        type(analysis_file), intent(in) :: file
        logical, intent(out) :: ok
        ok = .false.
        if (.not. allocated(self%imports)) return
        call file%select_view(self%imports, i, ok)
    end subroutine select_file

    subroutine select_view(self, reader, i, ok)
        class(analysis_file), intent(in) :: self
        type(project_lookup), intent(inout) :: reader
        integer, intent(in) :: i
        logical, intent(out) :: ok
        if (allocated(self%joined%stmt)) then
            call reader%select_view(i, self%joined, ok)
        else
            call reader%select_view(i, self%source%index%view, ok)
        end if
    end subroutine select_view

    function format_request(style, config) result(req)
        type(policy), intent(in) :: style
        type(options), intent(in) :: config
        type(analysis_request) :: req
        req%capture_headers = style%enabled(commas) .or. style%enabled(addition).or. &
            any(style%enabled(intrinsic_case:identifier_case))
        req%semantic = req%capture_headers .or. any(style%enabled(indentation:addition)) .or. &
            style%enabled(continuation_indent).or.style%enabled(split_statements).or. &
            (config%enabled .and. (any(style%enabled(1:commas)).or.any(style%enabled(continuation_indent:))))
        req%physical_units = .not.req%semantic.or.allocated(style%protect)
    end function format_request

    subroutine prepare_format(self, style, plan, project, i, path)
        class(analysis_file), target, intent(in) :: self
        type(policy), intent(in) :: style
        type(format_plan), intent(out) :: plan
        character(*), optional, intent(in) :: path
        type(analysis_set), optional, intent(in) :: project
        integer, optional, intent(in) :: i
        type(analysis_set), target :: local
        type(edit_batch) :: layout
        type(binding_map) :: linked
        type(token_view) :: v
        logical :: ok
        if (.not. allocated(self%source%text)) then
            plan%failure = 'no source snapshot'
            return
        end if
        if (.not. allocated(self%source%index%ends)) then
            plan%failure = 'formatting requires token tables'
            return
        end if
        if (self%source%index%fixed) then
            plan%failure = 'fixed-form formatting is unsupported'
            return
        end if
        call self%tokens(v)
        if (.not. allocated(self%source%index%view%stmt) .and. any(style%enabled(commas:addition))) then
            plan%failure = 'semantic analysis required for selected rules'
            return
        end if
        ok = .true.
        associate(idx => self%source%index)
            if (present(project)) then
                if (.not. present(i)) error stop 'flint_analysis: missing project file index'
                if (project%bindings_linked) call file_bindings(project%units, i, idx%view, linked, ok)
            else if (style%enabled(commas).or.style%enabled(addition).or.any(style%enabled(intrinsic_case:identifier_case))) then
                call local%reserve(1)
                call local%capture(1, self, ok, .false., style%enabled(addition))
                if (ok) call local%link(.false., ok)
                if (ok) then
                    call file_bindings(local%units, 1, idx%view, linked, ok)
                else
                    ok = .true. ! Incomplete scopes still allow conservative physical edits.
                end if
            end if
            if (ok .and. (any(style%enabled(indentation:addition)).or.style%enabled(continuation_indent) &
                .or.style%enabled(split_statements))) &
                call diagnose(style, self%source%text, v%lo, v%source_hi, v%stmt, idx%ends(:idx%lexemes), &
                              idx%kinds(:idx%lexemes), idx%view, linked, plan%report, ok, layout)
            if (.not. ok) then
                plan%failure = 'inconsistent analysis snapshot'
                return
            end if
            call protected_lines(style,path,v,idx%ends(:idx%lexemes),idx%kinds(:idx%lexemes),plan%protected,plan%failure)
            if (allocated(plan%failure)) return
            call propose_spacing(style, v, idx, linked, plan%changes, ok)
            call plan%changes%combine(layout)
            if (ok) call propose_layout(style,self%source%text,v,idx,plan%changes)
            if (ok) call physical_edits(style,self%source%text,v,idx,plan%protected,plan%changes)
            if (.not. ok) plan%failure = 'conflicting spacing edits'
        end associate
    end subroutine prepare_format

    ! Return just the applicable spacing edits. This variant never emits
    ! diagnostics or writes files, even when the policy requests a diff.
    subroutine spacing_edits(self, style, changes, ok, blocked, project, i, path)
        class(analysis_file), intent(in) :: self
        type(policy), intent(in) :: style
        type(edit_batch), intent(out) :: changes
        logical, intent(out) :: ok, blocked
        character(*), optional, intent(in) :: path
        type(analysis_set), optional, intent(in) :: project
        integer, optional, intent(in) :: i
        type(format_plan) :: plan
        blocked = .false.
        call self%prepare_format(style, plan, project, i, path)
        ok = .not. allocated(plan%failure)
        if (.not. ok) return
        call move_alloc(plan%changes%items, changes%items)
        changes%count = plan%changes%count
        associate(idx => self%source%index)
            call check_lines(style, '', self%source%text, idx%ends(:idx%lexemes), idx%kinds(:idx%lexemes), &
                             .false., blocked, changes%items, changes%count, plan%protected, validate_only=.true.)
        end associate
    end subroutine spacing_edits

    subroutine check_format(self, style, plan, path, color, issues)
        class(analysis_file), intent(in) :: self
        type(policy), intent(in) :: style
        type(format_plan), intent(inout) :: plan
        character(*), intent(in) :: path
        logical, intent(in) :: color
        logical, intent(inout) :: issues
        if (.not. allocated(self%source%index%ends)) error stop 'flint_analysis: formatting requires token tables'
        associate(idx => self%source%index, raw => self%source%text, changes => plan%changes)
            call plan%report%emit(style%diagnostic_unit(), path, raw, issues,plan%protected)
            call check_lines(style, path, raw, idx%ends(:idx%lexemes), idx%kinds(:idx%lexemes), &
                             color, issues, changes%items, changes%count, plan%protected)
        end associate
    end subroutine check_format
end module
