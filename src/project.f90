! Project analysis API. Summarize files independently, link their summaries,
! then select a view for token-level queries. Keep the summaries and the
! external group alive while any linked unit or reader borrows them.
module project
    use project_names, only: names, sort_names
    use project_model, only: project_file, unit_model, project_unit, call_ref, linked_type, visible, parameter_type
    use project_model, only: site_call, site_designator, site_operand, site_import, site_extends, site_type, site_dispatch
    use project_summary, only: summarize, project_map, source_map
    use project_link, only: collect_project, published
    use project_reader, only: project_lookup, file_bindings
    implicit none
    private
    public :: project_file, unit_model, project_unit, summarize, collect_project, published
    public :: names, visible, sort_names, project_map, source_map, call_ref
    public :: file_bindings, linked_type, project_lookup, parameter_type
    public :: site_call, site_designator, site_operand, site_import, site_extends, site_type, site_dispatch
end module project
