! Shared settings for argument parsing and report writers.
module report_options
    use flint_processor, only: processor_model, gfortran_model
    use feature_catalog, only: language_profile
    implicit none
    private
    public :: tag_options, graph_options, doc_options, cfg_options

    type cfg_options
        logical :: unreachable=.false., dominators=.false., loops=.false., reaching=.false.
        logical :: data_deps=.false., loop_deps=.false., vectorize=.false.
        logical :: candidates=.false., obstacles=.false., detailed=.false., strict_ieee=.false.
    end type

    type tag_options
        type(processor_model) :: processor=gfortran_model
        logical :: show_kinds=.false., assignments=.false.
        type(language_profile) :: profile
        logical :: features=.false.,inventory=.false.,list_features=.false.
        logical :: access=.false.
        logical :: expanded=.false.,grammar=.false.
        logical :: dependencies=.false.,unresolved=.false.
        logical :: expressions=.false., trees=.false., compact=.false., ascii=.false., types=.false.
        integer :: first=0,last=huge(0)
    end type

    integer, parameter, public :: graph_none = 0, graph_dot = 1, graph_d2 = 2
    character(3), parameter, public :: graph_label(*) = [character(3) :: 'dot', 'd2']
    type graph_options
        integer :: format = graph_none
        integer :: depth = 1
        logical :: include_private = .false., html = .false.
    end type

    integer, parameter, public :: markup_plain=1, markup_rst=2, markup_doxygen=3
    character(7), parameter, public :: markup_label(*) = [character(7) :: 'plain', 'rst', 'doxygen']
    type doc_options
        character(:), allocatable :: title,index_file,reports,source_url
        logical :: module_links=.false.
    end type
end module report_options
