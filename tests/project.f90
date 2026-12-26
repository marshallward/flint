! Linking, site resolution and type lookup across files.
program test_project
    use frontend, only: index_buffer, source_index
    use preprocessing, only: macro_table
    use declared_types, only: floating, boolean, unknown, derived, real_type
    use project, only: project_file, unit_model, project_unit, summarize, collect_project, names, sort_names, &
        linked_type, site_call, site_designator, site_operand, site_import, site_extends, site_type, site_dispatch
    use binding_maps, only: data_binding, procedure_binding, intrinsic_binding, &
        indirect_binding, ambiguous_binding, type_binding, binding_result, unbound
    use flint_statements, only: stmt_program
    implicit none
    call check_project()
    call check_site_forms()
    call check_scopes()
    call check_imports()
    call check_bindings()
    call check_resolution()
    call check_export_cache()
    call check_edges()
    call check_membership()
    call check_linked_types()
contains
    subroutine check_project()
        logical :: ok
        type(project_file), target :: files(2)
        type(unit_model), target :: external
        type(project_unit), allocatable :: units(:)
        integer :: i,target
        call summarize_buffer('subroutine run; use iso_fortran_env; use api; real, external :: value; '// &
            'call work; call sum(); print *, value(1), max(1,2); end',files(1))
        call summarize_buffer('module api; contains; subroutine work; end; subroutine sum; end; end module; '// &
            'real function value(i); integer i; value=i; end',files(2))
        ! Neither the input buffers nor their token tables survive here.
        call collect_project(files,external,units,ok)
        if (.not.ok) error stop 'Project linking failed'
        if (size(units(2)%calls)/=3) error stop 'Expected three calls and no edge to intrinsic max'
        do i=1,3
            target=units(2)%calls(i)%target
            if (target==0) error stop 'Unresolved procedure'
            if (units(target)%file/=2.or.units(target)%key/=units(2)%calls(i)%label) error stop 'Wrong call target'
        end do
    end subroutine check_project

    subroutine check_site_forms()
        logical :: ok
        character(*), parameter :: code = 'module client; use provider, only: base; '// &
            'type, extends(base) :: child; end type; contains; subroutine run; '// &
            'type(base) :: x; call x%work(); call work(); z=f(y)+a+b; end; end module'
        type(project_file), target :: files(1)
        type(project_unit), allocatable :: units(:)
        type(unit_model), target :: external
        integer, parameter :: forms(*) = [site_type, site_dispatch, site_call, site_designator, &
                                           site_operand, site_operand, site_operand]

        call summarize_buffer(code, files(1), navigation=.true., operands=.true.)
        associate(scopes => files(1)%units)
            if (scopes(1)%sites(1)%form /= site_import) error stop 'Missing USE site'
            if (scopes(2)%sites(1)%form /= site_extends) error stop 'Missing parent type site'
            if (scopes(3)%count /= size(forms)) error stop 'Unexpected procedure site count'
            if (any(scopes(3)%sites(:size(forms))%form /= forms)) error stop 'Incorrect occurrence forms'
        end associate

        ! Only the bare CALL and the designator are eligible for call edges.
        call collect_project(files, external, units, ok)
        if (.not. ok) error stop 'Failed to link site forms'
        if (size(units(4)%calls) /= 2) error stop 'Non-call site contributed a call edge'
        if (units(4)%bindings(2)%kind /= unbound) error stop 'Component dispatch bound by spelling'
    end subroutine check_site_forms

    subroutine check_scopes()
        logical :: ok
        type(project_file), target :: files(2)
        type(unit_model), target :: external
        type(project_unit), allocatable :: units(:)
        integer :: i
        call summarize_buffer('module api; contains; subroutine work; end; end module; '// &
            'subroutine work; end; integer function max(a,b); integer a,b; max=-1; end',files(1))
        call summarize_buffer('use api, other=>work; call work; call other; print *, max(1,2); end; '// &
            'subroutine run; call work; block; use api, only: work; call work; end block; end; '// &
            'subroutine explicit; integer, external :: max; print *, max(1,2); end',files(2))
        call collect_project(files,external,units,ok)
        if (.not.ok) error stop 'Scope linking failed'
        if (units(6)%unit%kind/=stmt_program) error stop 'Lost unnamed program'
        do i=6,7
            if (size(units(i)%calls)/=2) error stop 'Lost scoped call or linked intrinsic'
            if (.not.any(units(i)%calls%target==3)) error stop 'Missing module work'
            if (.not.any(units(i)%calls%target==4)) error stop 'Missing external work'
        end do
        if (size(units(9)%calls)/=1) error stop 'Lost explicit external'
        if (units(9)%calls(1)%target/=5) error stop 'Wrong explicit external'
        deallocate(units)
        call summarize_buffer('subroutine run; call max; end; subroutine max; end',files(1))
        call collect_project(files(:1),external,units,ok)
        if (.not.ok) error stop 'Subroutine linking failed'
        if (size(units(2)%calls)/=1) error stop 'Mistook subroutine for intrinsic function'
        if (units(2)%calls(1)%target/=3) error stop 'Wrong MAX subroutine'
    end subroutine check_scopes

    subroutine check_imports()
        type(project_file) :: files(64)
        integer :: i
        ! Concurrent independent summaries used to race in ifx's generated
        ! deep copy of the unrestricted USE array.
        !$omp parallel do
        do i=1,size(files)
            call summarize_buffer('subroutine run; use, intrinsic :: iso_fortran_env; '// &
                'use :: a, local=>remote; use b, only: x, operator(+), read(formatted); use, non_intrinsic :: c; '// &
                'block; use d, only:; use e, other=>remote; end block; end',files(i))
        end do
        !$omp end parallel do
        do i=1,size(files)
            if (files(i)%units(1)%imports%n /= 2) error stop 'Generic syntax introduced an ordinary name'
            associate(outer=>files(i)%units(1)%uses,inner=>files(i)%units(2)%uses)
                if (size(outer)/=3.or.size(inner)/=1) error stop 'Wrong wildcard scope or count'
                if (outer(1)%module_name/='iso_fortran_env') error stop 'Lost intrinsic module'
                if (outer(2)%module_name/='a'.or.outer(3)%module_name/='c'.or.inner(1)%module_name/='e') &
                    error stop 'Wrong wildcard order'
                if (.not.outer(2)%excluded%has('remote').or.outer(3)%excluded%has('remote').or. &
                    .not.inner(1)%excluded%has('remote')) error stop 'Lost or leaked USE rename'
            end associate
        end do
    end subroutine check_imports

    subroutine check_bindings()
        logical :: ok
        type(project_file), target :: files(2)
        type(unit_model), target :: external
        type(project_unit), allocatable :: units(:)
        call summarize_buffer('subroutine run(cb); use api, only: table, pair; procedure(real) cb; '// &
            'real score; print *,table(1),table(2),max(1,2),cb(1),score(1),pair(1); '// &
            'block; use api; use other; call work; end block; end',files(1))
        call summarize_buffer('module api; real table(2); type pair; integer n; end type; '// &
            'contains; subroutine work; end; end module; module other; contains; subroutine work; end; '// &
            'end module; real function score(i); integer i; score=i; end',files(2))
        call collect_project(files,external,units,ok)
        if (.not.ok) error stop 'Binding project failed'
        associate(b=>units(2)%bindings)
            if (size(b)/=7) error stop 'Lost occurrences'
            if (any(b%kind/=[data_binding,data_binding,intrinsic_binding,indirect_binding, &
                procedure_binding,type_binding,ambiguous_binding])) error stop 'Incorrect occurrence binding'
            if (b(1)%owner/=b(2)%owner.or.b(1)%entity/=b(2)%entity) error stop 'Repeated reference changed identity'
            if (b(1)%numeric/=real_type.or.units(b(1)%owner)%key/='api') error stop 'Lost imported declaration'
            if (units(b(5)%owner)%key/='score') error stop 'Lost typed function'
        end associate
        if (size(units(2)%calls)/=2) error stop 'Non-call entered presentation edges'
    end subroutine check_bindings

    subroutine check_resolution()
        use project_resolution, only: lookup_cache, resolve
        logical :: ok
        type(project_file), target :: files(2)
        type(project_unit), allocatable :: units(:)
        type(unit_model), target :: external
        type(lookup_cache), allocatable :: cache
        type(binding_result) :: answer
        character(:), allocatable :: origin, remote
        logical :: incomplete

        call summarize_buffer('subroutine run; real score; end', files(1))
        call summarize_buffer('real function score(); end; subroutine max(); end', files(2))
        call collect_project(files, external, units, ok, bindings_only=.true., saved_cache=cache)
        if (.not.ok) error stop 'Resolution fixture'
        answer = resolve(units, cache, 2, 'score', site_operand, origin, remote)
        if (answer%kind /= data_binding) error stop 'Scalar treated as a call'
        answer = resolve(units, cache, 2, 'score', site_designator, origin, remote)
        if (answer%kind /= procedure_binding .or. answer%owner /= 3) error stop 'Typed external lookup'
        answer = resolve(units, cache, 2, 'max', site_operand, origin, remote)
        if (answer%kind /= unbound) error stop 'Global fallback for a lexical name'
        answer = resolve(units, cache, 2, 'max', site_designator, origin, remote)
        if (answer%kind /= intrinsic_binding) error stop 'Subroutine hid intrinsic function'
        answer = resolve(units, cache, 2, 'max', site_call, origin, remote)
        if (answer%kind /= procedure_binding .or. answer%owner /= 4) error stop 'External CALL lookup'

        call summarize_buffer('subroutine run; use api; end', files(1))
        call summarize_buffer('module api; end module; module api; end module', files(2))
        call collect_project(files, external, units, ok, bindings_only=.true., saved_cache=cache)
        if (.not.ok) error stop 'Duplicate provider prevented unrelated queries'
        answer = resolve(units, cache, 2, 'x', site_operand, origin, remote, incomplete=incomplete)
        if (answer%kind /= ambiguous_binding .or. incomplete) error stop 'Duplicate provider treated as missing'
        call collect_project(files(:1), external, units, ok, bindings_only=.true., saved_cache=cache)
        if (.not.ok) error stop 'Missing provider prevented unrelated queries'
        answer = resolve(units, cache, 2, 'x', site_operand, origin, remote, incomplete=incomplete)
        if (answer%kind /= unbound .or. .not.incomplete) error stop 'Missing wildcard provider lost'
    end subroutine check_resolution

    subroutine check_export_cache()
        use binding_maps, only: opaque_binding
        use project_resolution, only: lookup_cache, resolve
        logical :: ok
        type(project_file), target :: files(1)
        type(project_unit), allocatable :: units(:)
        type(unit_model), target :: external
        type(lookup_cache), allocatable :: cache
        type(binding_result) :: answer
        character(:), allocatable :: origin, remote, code
        character(8) :: key
        logical :: incomplete
        integer :: i, pass

        code = 'module api; use missing, only: alias=>original; integer known; end module; '// &
               'subroutine run; use api; call alias;'
        do i=1,600
            write(key,'(a,i4.4)') 'miss', i
            code = code//'call '//key//';'
        end do
        call summarize_buffer(code//'end; subroutine again; use api; call alias; end', files(1))
        call collect_project(files, external, units, ok)
        if (.not.ok) error stop 'Navigation cache fixture'
        if (size(units(4)%calls) /= 1) error stop 'Lost cached CALL'
        associate(edge => units(4)%calls(1))
            if (edge%origin /= 'missing' .or. edge%remote /= 'original') error stop 'Lost re-export provenance'
        end associate

        ! Typed inquiries preserve an opaque binding for this alias.
        ! Only the call graph carries the remote spelling to its consumer.
        call collect_project(files, external, units, ok, bindings_only=.true., saved_cache=cache)
        if (.not.ok) error stop 'Cache fixture'
        do pass=1,2
            answer = resolve(units, cache, 3, 'alias', site_operand, origin, remote)
            if (answer%kind /= opaque_binding) error stop 'Lost opaque re-export'
            answer = resolve(units, cache, 3, 'known', site_operand, origin, remote)
            if (answer%kind /= data_binding .or. answer%owner /= 2) error stop 'Lost module object'
            ! Force multiple growths, then revisit both hits and misses.
            do i=1,600
                write(key,'(a,i4.4)') 'miss', i
                answer = resolve(units, cache, 3, key, site_operand, origin, remote, incomplete=incomplete)
                if (answer%kind /= unbound .or. incomplete) error stop 'Cached miss changed identity'
            end do
        end do
    end subroutine check_export_cache

    subroutine check_edges()
        logical :: ok
        type(project_file), target :: files(2)
        type(unit_model), target :: external
        type(project_unit), allocatable :: units(:)
        character(:), allocatable :: code,defs
        character(4) :: key
        integer :: i
        code='subroutine run;'
        defs=''
        do i=64,1,-1
            write(key,'(a,i3.3)') 'p',i
            code=code//'call '//key//';call P'//key(2:)//';block;call '//key//';end block;'
            defs=defs//'subroutine '//key//';end;'
        end do
        call summarize_buffer(code//'end',files(1))
        call summarize_buffer(defs,files(2))
        call collect_project(files,external,units,ok)
        if (.not.ok.or.size(units(2)%calls)/=64) error stop 'Duplicated edges'
        if (size(units(2)%bindings)/=192) error stop 'Lost repeated or block occurrences'
        do i=1,64
            write(key,'(a,i3.3)') 'p',i
            associate(d=>units(2)%unit,site=>units(2)%unit%sites(3*(64-i)+2))
                if (d%spellings(site%first:site%last)/='P'//key(2:)) error stop 'Lost occurrence spelling'
            end associate
            if (units(2)%calls(i)%label/=key) error stop 'Incorrect edge order'
            if (units(units(2)%calls(i)%target)%key/=key) error stop 'Incorrect sibling lookup'
        end do
    end subroutine check_edges

    subroutine check_membership()
        type(names) :: words
        character(32) :: key
        integer :: i,slot
        do i=4096,1,-1
            write(key,'(a,i4.4)') 'field_',i
            call words%add(trim(key),slot)
            if (slot/=4097-i) error stop 'Lost insertion order'
        end do
        call sort_names(words)
        do i=1,4096
            write(key,'(a,i4.4)') 'field_',i
            call words%add(key,slot)
            if (slot/=i) error stop 'Stale sorted membership index'
        end do
        if (words%n/=4096.or.words%has('field_4097')) error stop 'Incorrect membership'
    end subroutine check_membership

    subroutine check_linked_types()
        logical :: ok
        character(*), parameter :: provider='module api; integer, parameter :: wp=8; '// &
            'type :: box; real(kind=WP), dimension(3) :: a,b(max(1,2),2); logical :: active; '// &
            'double precision :: d; real(kind=kind(1.0)) :: e; end type; end module'
        character(*), parameter :: client='module user; use api, only: grid=>box; integer, parameter :: wp=4; '// &
            'type(grid) :: x,y(2); dimension first(2); real first,last; dimension last(3); end module'
        type(project_file), target :: files(3)
        type(unit_model), target :: external
        type(project_unit), allocatable :: units(:)
        type(linked_type) :: info
        integer :: box,i
        ! Each source view is destroyed on return from summarize_buffer.
        call summarize_buffer(client,files(1),types=.true.)
        call summarize_buffer(provider,files(2),types=.true.)
        call collect_project(files(:2),external,units,ok,bindings_only=.true.)
        if (.not.ok) error stop 'Typed project failed'
        if (units(2)%unit%count/=1) error stop 'Expected one shared declaration type site'
        info=units(2)%type_of(units(2)%unit%objects%locate('x'))
        box=info%definition
        if (info%category/=derived.or.info%rank/=0.or.box==0) error stop 'Missing renamed type'
        if (units(box)%key/='box'.or.units(box)%file/=2) error stop 'Wrong type owner'
        info=units(2)%type_of(units(2)%unit%objects%locate('y'))
        if (info%definition/=box.or.info%rank/=1) error stop 'Lost shared type identity'
        do i=1,2
            info=units(box)%type_of(i)
            if (info%category/=floating.or.info%rank/=i) error stop 'Lost member rank'
            if (.not.allocated(info%selector)) error stop 'Missing member kind'
            if (info%selector/='WP') error stop 'Reinterpreted provider selector'
        end do
        info=units(box)%type_of(3)
        if (info%category/=boolean.or..not.info%default_kind) error stop 'Lost logical component'
        info=units(box)%type_of(4)
        if (.not.info%double_precision) error stop 'Lost double precision'
        info=units(box)%type_of(5)
        if (info%selector/='kind ( 1.0 )') error stop 'Lost selector on table growth'
        do i=4,5
            info=units(2)%type_of(i)
            if (info%rank /= 1 .or. info%category /= floating) error stop 'Lost separate DIMENSION rank'
        end do
        ! Link the same summary again with its provider absent.
        call collect_project(files(:1),external,units,ok,bindings_only=.true.)
        if (.not.ok) error stop 'Incomplete typed project failed'
        info=units(2)%type_of(2)
        if (info%category/=derived.or.info%definition/=0) error stop 'Stale type definition'
        call summarize_buffer(provider,files(3),types=.true.)
        call collect_project(files,external,units,ok,bindings_only=.true.)
        if (.not.ok) error stop 'Ambiguous typed project failed'
        info=units(2)%type_of(2)
        if (info%definition/=0) error stop 'Ambiguous type resolved to one provider'
        call summarize_buffer(provider,files(2))
        if (allocated(files(2)%units(2)%types)) error stop 'Unrequested type table'
        call collect_project(files(2:2),external,units,ok)
        if (.not.ok) error stop 'Untyped project failed'
        info=units(3)%type_of(1)
        if (info%category/=unknown.or.info%rank/=-1) error stop 'Unrequested facts'
    end subroutine check_linked_types

    subroutine summarize_buffer(code,file,types,navigation,operands)
        character(*), intent(in) :: code
        type(project_file), intent(out) :: file
        logical, optional, intent(in) :: types,navigation,operands
        type(source_index) :: idx
        type(macro_table) :: macros
        character :: text(len(code))
        logical :: ok
        text=transfer(code,text)
        call index_buffer('memory',text,idx,ok,standard=.true.,physical_units=.false.,macros=macros)
        if (.not.ok) error stop 'Project source analysis failed'
        call summarize(idx%view,file,ok,types=types,navigation=navigation,operands=operands)
        if (.not.ok) error stop 'Project summary failed'
    end subroutine summarize_buffer
end program test_project
