! Storage shared by the summary, linker and reader. A project_file owns
! its units and their spellings. A project_unit borrows a unit_model and
! stores the bindings specific to one link.
module project_model
    use storage_layouts, only: storage_layout
    use array_characteristics, only: array_info
    use bound_expressions, only: pending_bounds
    use kind_queries, only: kind_query
    use procedure_interfaces, only: procedure_interface
    use iso_fortran_env, only: int16
    use declared_types, only: is_constant
    use macro_records, only: snapshot_id
    use binding_maps, only: binding_result, type_binding
    use declared_types, only: unknown, whole, string_type
    use intrinsic_modules, only: parameter_rank, character_parameter
    use project_names, only: names, name_index
    implicit none
    private
    public :: project_file, unit_model, project_unit, call_ref, linked_type, visible
    public :: call_site, object_info, object_type, default_kind, double_kind, parameter_type

    ! Form describes the written occurrence before resolution. In particular,
    ! a designator followed by parentheses may turn out to be an array.
    integer, parameter, public :: site_call = 1, site_designator = 2, site_operand = 3
    integer, parameter, public :: site_import = 4, site_extends = 5, site_type = 6, site_dispatch = 7

    type call_site
        integer :: scope, offset, token, first, last, form
    end type

    type use_edge
        character(:), allocatable :: module_name
        type(names) :: excluded
        integer :: preference
        logical :: standard = .false.
    end type

    type named_import
        character(:), allocatable :: local, module_name, remote
        integer :: preference
    end type

    type import_list
        type(named_import), allocatable :: list(:)
        integer :: n = 0
    end type

    type object_info
        integer :: numeric = 0,declaration = 0
        logical :: scalar_type_only = .false.,indirect = .false.
    end type

    ! Optional, indexed by the same object slots as facts. Positive kind
    ! indices refer to spellings owned by the declaring unit. A type site
    ! is local to this summary; its binding belongs to one project link.
    integer, parameter :: default_kind = -1, double_kind = -2
    type object_type
        type(array_info), allocatable :: bounds
        type(pending_bounds), allocatable :: pending
        integer :: category = unknown, rank = -1, kind = 0, site = 0
        integer :: name_token = 0, initializer=0
        integer :: char_length=-1
        integer(int16) :: storage_bytes=0
        integer(int16) :: attributes = 0
    end type

    type type_table
        type(names), allocatable :: assignments
        logical :: incomplete_assignment=.false.
        type(procedure_interface), allocatable :: interface
        type(object_type), allocatable :: objects(:)
        type(names) :: selectors
        type(kind_query), allocatable :: queries(:)
        integer :: nqueries=0
        integer :: result_slot = 0
        logical :: elemental = .false.
    end type

    type linked_type
        integer :: category = unknown, rank = -1, definition = 0
        character(:), allocatable :: selector
        logical :: default_kind = .false., double_precision = .false.
        integer(int16) :: attributes = 0
        type(kind_query) :: query
        logical :: use_associated=.false.
        type(array_info) :: bounds
        integer :: char_length=-1
        integer(int16) :: storage_bytes=0
    end type

    type unit_model
        character(:), allocatable :: name, host
        ! The synthetic external group owns one identity per input, even
        ! for empty files and incomplete scopes with no linked units.
        type(snapshot_id), allocatable :: snapshots(:)
        integer :: result_numeric = 0,offset = 0
        ! Opening statement code, or stmt_external for the synthetic root.
        integer :: kind
        integer :: parent = 0,opening = 0
        logical :: abstract = .false., default_public = .true., body = .false.
        logical :: module_interface = .false.
        type(names) :: args, exports, hidden, specifics
        type(import_list) :: imports
        ! Absent permits all host names. An allocated empty set permits none.
        type(names), allocatable :: host_names
        type(use_edge), allocatable :: uses(:)
        type(call_site), allocatable :: sites(:)
        character(:), allocatable :: spellings
        integer :: count = 0
        type(names) :: objects, externals, intrinsics
        type(object_info), allocatable :: facts(:)
        type(type_table), allocatable :: types
        type(storage_layout), allocatable :: layout
    end type

    type project_file
        type(snapshot_id) :: snapshot
        type(unit_model), allocatable :: units(:)
        ! Optional per-scope references for the public procedure audit.
        type(names), allocatable :: references(:)
        logical :: complete = .false.
        ! One label per external source, independent of its exported names.
        character(:), allocatable :: dependency_path
    end type

    type call_ref
        character(:), allocatable :: label, origin, remote
        integer :: target = 0
        logical :: ambiguous = .false.
    end type

    type project_unit
        type(unit_model), pointer :: unit => null()
        type(call_ref), allocatable :: calls(:)
        type(binding_result), allocatable :: bindings(:)
        integer, allocatable :: specifics(:)
        integer :: file = 0, local = 0
        character(:), allocatable :: key
        ! Root is the containing module, submodule or external group.
        ! Parent follows host association, including across module roots.
        integer :: parent = 0,root = 0
        logical :: has_submodules = .false.
        ! R1541 inherits the dummies and result, not the interface's scope.
        integer :: interface_owner = 0
        integer :: first_child = 0, next_sibling = 0
        type(name_index), allocatable :: children
    contains
        procedure :: type_of
    end type
contains
    function parameter_type(id) result(info)
        integer, intent(in) :: id
        type(linked_type) :: info
        if (id <= 0) return
        ! Table 18.1 characters use default kind when C_CHAR is negative.
        ! Without a target, only the category and rank are unconditional.
        if (character_parameter(id)) then
            info = linked_type(string_type, 0, char_length=1)
        else
            info = linked_type(whole, parameter_rank(id), default_kind=.true.)
        end if
        info%attributes = is_constant
    end function

    logical function visible(unit,key)
        type(unit_model), intent(in) :: unit
        character(*), intent(in) :: key
        visible = unit%exports%has(key) .or. (unit%default_public .and. .not. unit%hidden%has(key))
    end function

    ! Query the declaring unit, including for a renamed import. Never
    ! interpret a declaration statement number in the caller's view.
    function type_of(self,slot) result(info)
        class(project_unit), intent(in) :: self
        integer, intent(in) :: slot
        type(linked_type) :: info
        if (.not. associated(self%unit)) return
        if (.not. allocated(self%unit%types)) return
        if (slot < 1 .or. slot > self%unit%objects%n) return
        associate(t => self%unit%types%objects(slot))
            info%category = t%category
            info%storage_bytes=t%storage_bytes
            info%char_length=t%char_length
            info%rank = t%rank
            if (allocated(t%bounds)) info%bounds=t%bounds
            info%attributes = t%attributes
            info%default_kind = t%kind == default_kind
            info%double_precision = t%kind == double_kind
            if (t%kind > 0) info%selector = self%unit%types%selectors%list(t%kind)%value
            if (t%kind < double_kind) then
                info%query=self%unit%types%queries(double_kind-t%kind)
                info%selector=self%unit%types%selectors%list(info%query%spelling)%value
            end if
            if (t%site == 0 .or. .not. allocated(self%bindings)) return
            associate(answer => self%bindings(t%site))
                if (answer%kind == type_binding) info%definition = answer%owner
            end associate
        end associate
    end function
end module project_model
