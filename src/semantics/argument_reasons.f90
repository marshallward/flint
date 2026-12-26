! Stable labels for call-site evidence, independent of the signature provider.
module argument_reasons
    implicit none
    integer, parameter :: dummy_unknown=52, rank_mismatch=53, definable_required=54, sequence_association=55
    integer, parameter :: association=1, array_required=2, array_unknown=3, availability=4, &
        assumed_size_dim=5, dim_integer=6, dim_range=7, dim_unknown=8, kind_integer=9, &
        kind_constant=10, kind_unknown=11, optional_dummy=12, allocatable_required=13, allocated_rank=14, &
        pointer_required=15, target_required=16, target_rank=17, target_type=18, target_kind=19, pointer_status=20, &
        intrinsic_type=21, data_object=22, source_assumed_size=23, source_unknown=24, source_availability=25, &
        dim_optional=26, logical_array=27, numeric_array=28, ordered_array=29, mask_logical=30, mask_unknown=31, &
        mask_shape=32, mask_shape_unknown=33, dim_or_mask=34, reduction_shape=35, numeric_required=36, &
        real_required=37, complex_required=38, real_complex_required=39, value_domain=40
    integer, parameter :: arithmetic_required=41, integer_required=42, type_mismatch=43, kind_mismatch=44, &
                          shape_mismatch=45, shape_unknown=46, default_real=47
    integer, parameter :: logical_required=48, complex_with_y=49, y_or_kind=50
    integer, parameter :: ordered_required=51
    integer, parameter :: actual_unknown=56, derived_compatibility=57, procedure_dummy=58, rank_unknown=59
    integer, parameter :: sequence_short=60
    integer, parameter :: character_required=61, character_length=62
    character(24), parameter :: argument_reason_label(0:62)=[character(24) :: '', 'association', &
        'array_required','array_unknown','array_availability','assumed_size_dim','dim_integer_scalar', &
        'dim_range','dim_unknown','kind_integer_scalar','kind_constant','kind_unknown', &
        'optional_dummy','allocatable_required','allocated_rank','pointer_required','target_required', &
        'target_rank','target_type','target_kind','pointer_status','intrinsic_type','data_object', &
        'source_assumed_size','source_unknown','source_availability','dim_optional','logical_array', &
        'numeric_array','ordered_array','mask_logical','mask_unknown','mask_shape','mask_shape_unknown', &
        'dim_or_mask','reduction_shape','numeric_required','real_required','complex_required', &
        'real_or_complex_required','value_domain','integer_or_real_required','integer_required', &
        'type_mismatch','kind_mismatch','shape_mismatch','shape_unknown','default_real', &
        'logical_required','complex_with_y','y_or_kind','ordered_required', &
        'dummy_unknown','rank_mismatch','definable_required','sequence_association', &
        'actual_unknown','derived_compatibility','procedure_dummy','rank_unknown','sequence_short', &
        'character_required','character_length']
end module argument_reasons
