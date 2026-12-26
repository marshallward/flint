! Native callable catalog. Keep modeled and listed names separately sorted.
! A listed name alone supplies no argument or result rule.
type(intrinsic_entry), parameter :: procedures(*) = [ &
    intrinsic_entry('abs', generic_function, absolute_value, a_form, abs_check), &
    intrinsic_entry('achar', generic_function, character_result, character_form, achar_check), &
    intrinsic_entry('acos', generic_function, real_complex_result, x_form, unit_check), &
    intrinsic_entry('acosd', generic_function, real_result, x_form, real_unit_check), &
    intrinsic_entry('acosh', generic_function, real_complex_result, x_form, real_complex_check), &
    intrinsic_entry('acospi', generic_function, real_result, x_form, real_unit_check), &
    intrinsic_entry('adjustl', generic_function, adjust_string, string_form, adjust_check), &
    intrinsic_entry('adjustr', generic_function, adjust_string, string_form, adjust_check), &
    intrinsic_entry('aimag', generic_function, imaginary_part, z_form, complex_check), &
    intrinsic_entry('aint', generic_function, round_real, conversion_form, rounding_check), &
    intrinsic_entry('all', generic_function, logical_reduction, mask_form, logical_check), &
    intrinsic_entry('allocated', generic_function, logical_inquiry, allocated_form, allocated_check), &
    intrinsic_entry('anint', generic_function, round_real, conversion_form, rounding_check), &
    intrinsic_entry('any', generic_function, logical_reduction, mask_form, logical_check), &
    intrinsic_entry('asin', generic_function, real_complex_result, x_form, unit_check), &
    intrinsic_entry('asind', generic_function, real_result, x_form, real_unit_check), &
    intrinsic_entry('asinh', generic_function, real_complex_result, x_form, real_complex_check), &
    intrinsic_entry('asinpi', generic_function, real_result, x_form, real_unit_check), &
    intrinsic_entry('associated', generic_function, logical_inquiry, pointer_form, associated_check), &
    intrinsic_entry('atan', generic_function, angle_result, angle_form, atan_check), &
    intrinsic_entry('atan2', generic_function, real_pair, yx_form, angle_check), &
    intrinsic_entry('atan2d', generic_function, real_pair, yx_form, angle_check), &
    intrinsic_entry('atan2pi', generic_function, real_pair, yx_form, angle_check), &
    intrinsic_entry('atand', generic_function, real_pair, angle_form, angle_check), &
    intrinsic_entry('atanh', generic_function, real_complex_result, x_form, real_complex_check), &
    intrinsic_entry('atanpi', generic_function, real_pair, angle_form, angle_check), &
    intrinsic_entry('bessel_j0', generic_function, real_result, x_form, real_check), &
    intrinsic_entry('bessel_j1', generic_function, real_result, x_form, real_check), &
    intrinsic_entry('bessel_y0', generic_function, real_result, x_form, positive_check), &
    intrinsic_entry('bessel_y1', generic_function, real_result, x_form, positive_check), &
    intrinsic_entry('ceiling', generic_function, round_integer, conversion_form, rounding_check), &
    intrinsic_entry('char', generic_function, character_result, character_form, char_check), &
    intrinsic_entry('cmplx', generic_function, to_complex, complex_form, cmplx_check), &
    intrinsic_entry('conjg', generic_function, complex_result, z_form, complex_check), &
    intrinsic_entry('cos', generic_function, real_complex_result, x_form, real_complex_check), &
    intrinsic_entry('cosd', generic_function, real_result, x_form, real_check), &
    intrinsic_entry('cosh', generic_function, real_complex_result, x_form, real_complex_check), &
    intrinsic_entry('cospi', generic_function, real_result, x_form, real_check), &
    intrinsic_entry('count', generic_function, count_reduction, count_form, count_check), &
    intrinsic_entry('dble', generic_function, to_double, a_form, conversion_check), &
    intrinsic_entry('dim', generic_function, arithmetic_pair, xy_form, dim_check), &
    intrinsic_entry('dprod', generic_function, double_pair, xy_form, dprod_check), &
    intrinsic_entry('erf', generic_function, real_result, x_form, real_check), &
    intrinsic_entry('erfc', generic_function, real_result, x_form, real_check), &
    intrinsic_entry('erfc_scaled', generic_function, real_result, x_form, real_check), &
    intrinsic_entry('exp', generic_function, real_complex_result, x_form, real_complex_check), &
    intrinsic_entry('exponent', generic_function, round_integer, x_form, real_check), &
    intrinsic_entry('floor', generic_function, round_integer, conversion_form, rounding_check), &
    intrinsic_entry('fraction', generic_function, real_result, x_form, real_check), &
    intrinsic_entry('gamma', generic_function, real_result, x_form, gamma_check), &
    intrinsic_entry('huge', generic_function, huge_result, x_form, huge_check), &
    intrinsic_entry('hypot', generic_function, real_pair, xy_form, hypot_check), &
    intrinsic_entry('iachar', generic_function, character_integer, code_form, code_check), &
    intrinsic_entry('ichar', generic_function, character_integer, code_form, code_check), &
    intrinsic_entry('ieee_is_finite', ieee_procedure, ieee_predicate, x_form, real_check), &
    intrinsic_entry('ieee_is_nan', ieee_procedure, ieee_predicate, x_form, real_check), &
    intrinsic_entry('image_index', generic_function, integer_inquiry, index_form), &
    intrinsic_entry('index', generic_function, search_result, search_form, search_check), &
    intrinsic_entry('int', generic_function, to_integer, conversion_form, conversion_check), &
    intrinsic_entry('kind', generic_function, integer_inquiry, x_form, kind_check), &
    intrinsic_entry('lbound', generic_function, bound_result, size_form, lbound_check), &
    intrinsic_entry('lcobound', generic_function, cobound_result, cobound_form), &
    intrinsic_entry('len', generic_function, length_result, string_kind_form, length_check), &
    intrinsic_entry('len_trim', generic_function, character_integer, string_kind_form, trimmed_check), &
    intrinsic_entry('lge', generic_function, lexical_result, lexical_form, lexical_check), &
    intrinsic_entry('lgt', generic_function, lexical_result, lexical_form, lexical_check), &
    intrinsic_entry('lle', generic_function, lexical_result, lexical_form, lexical_check), &
    intrinsic_entry('llt', generic_function, lexical_result, lexical_form, lexical_check), &
    intrinsic_entry('log', generic_function, real_complex_result, x_form, log_check), &
    intrinsic_entry('log10', generic_function, real_result, x_form, positive_check), &
    intrinsic_entry('log_gamma', generic_function, real_result, x_form, gamma_check), &
    intrinsic_entry('logical', generic_function, to_logical, logical_form, logical_conversion_check), &
    intrinsic_entry('max', generic_function, extremum, extrema_form, extrema_check), &
    intrinsic_entry('maxval', generic_function, ordered_reduction, reduction_form, ordered_check), &
    intrinsic_entry('min', generic_function, extremum, extrema_form, extrema_check), &
    intrinsic_entry('minval', generic_function, ordered_reduction, reduction_form, ordered_check), &
    intrinsic_entry('mod', generic_function, arithmetic_pair, ap_form, remainder_check), &
    intrinsic_entry('modulo', generic_function, arithmetic_pair, ap_form, remainder_check), &
    intrinsic_entry('nearest', generic_function, real_pair, xs_form, nearest_check), &
    intrinsic_entry('nint', generic_function, round_integer, conversion_form, rounding_check), &
    intrinsic_entry('null', generic_function, contextual, mold_form), &
    intrinsic_entry('num_images', generic_function, integer_inquiry, team_form), &
    intrinsic_entry('present', generic_function, logical_inquiry, a_form, present_check), &
    intrinsic_entry('product', generic_function, numeric_reduction, reduction_form, numeric_check), &
    intrinsic_entry('rank', generic_function, integer_inquiry, a_form, rank_check), &
    intrinsic_entry('real', generic_function, to_real, conversion_form, conversion_check), &
    intrinsic_entry('repeat', generic_function, repeat_string, repeat_form, repeat_check), &
    intrinsic_entry('reshape', generic_function, reshape_result, reshape_form, reshape_check), &
    intrinsic_entry('rrspacing', generic_function, real_result, x_form, real_check), &
    intrinsic_entry('scale', generic_function, real_pair, xi_form, scale_check), &
    intrinsic_entry('scan', generic_function, search_result, set_form, search_check), &
    intrinsic_entry('selected_char_kind', generic_function, integer_inquiry, char_kind_form, select_char_check), &
    intrinsic_entry('selected_int_kind', generic_function, integer_inquiry, int_kind_form, select_int_check), &
    intrinsic_entry('selected_logical_kind', generic_function, integer_inquiry, logical_kind_form, select_logical_check), &
    intrinsic_entry('selected_real_kind', generic_function, integer_inquiry, real_kind_form, select_real_check), &
    intrinsic_entry('set_exponent', generic_function, real_pair, xi_form, scale_check), &
    intrinsic_entry('shape', generic_function, array_shape, shape_form, shape_check), &
    intrinsic_entry('sign', generic_function, arithmetic_pair, ab_form, sign_check), &
    intrinsic_entry('sin', generic_function, real_complex_result, x_form, real_complex_check), &
    intrinsic_entry('sind', generic_function, real_result, x_form, real_check), &
    intrinsic_entry('sinh', generic_function, real_complex_result, x_form, real_complex_check), &
    intrinsic_entry('sinpi', generic_function, real_result, x_form, real_check), &
    intrinsic_entry('size', generic_function, array_size, size_form, size_check), &
    intrinsic_entry('spacing', generic_function, real_result, x_form, real_check), &
    intrinsic_entry('sqrt', generic_function, real_complex_result, x_form, sqrt_check), &
    intrinsic_entry('sum', generic_function, numeric_reduction, reduction_form, numeric_check), &
    intrinsic_entry('tan', generic_function, real_complex_result, x_form, real_complex_check), &
    intrinsic_entry('tand', generic_function, real_result, x_form, real_check), &
    intrinsic_entry('tanh', generic_function, real_complex_result, x_form, real_complex_check), &
    intrinsic_entry('tanpi', generic_function, real_result, x_form, real_check), &
    intrinsic_entry('this_image', generic_function, image_number, image_form), &
    intrinsic_entry('trim', generic_function, trim_string, string_form, trim_check), &
    intrinsic_entry('ubound', generic_function, bound_result, size_form, ubound_check), &
    intrinsic_entry('ucobound', generic_function, cobound_result, cobound_form), &
    intrinsic_entry('verify', generic_function, search_result, set_form, search_check), &
    ! Listed spellings for formatting and external name lookup.
    intrinsic_entry('abort', other_callable), intrinsic_entry('access', other_callable), &
    intrinsic_entry('alarm', other_callable), &
    intrinsic_entry('allocate', other_callable), intrinsic_entry('alog', specific_function), &
    intrinsic_entry('and', other_callable), &
    intrinsic_entry('atomic_add', generic_subroutine), intrinsic_entry('atomic_and', generic_subroutine), &
    intrinsic_entry('atomic_cas', generic_subroutine), intrinsic_entry('atomic_define', generic_subroutine), &
    intrinsic_entry('atomic_fetch_add', generic_subroutine), intrinsic_entry('atomic_fetch_and', generic_subroutine), &
    intrinsic_entry('atomic_fetch_or', generic_subroutine), intrinsic_entry('atomic_fetch_xor', generic_subroutine), &
    intrinsic_entry('atomic_or', generic_subroutine), intrinsic_entry('atomic_ref', generic_subroutine), &
    intrinsic_entry('atomic_xor', generic_subroutine), intrinsic_entry('backtrace', other_callable), &
    intrinsic_entry('bessel_jn', generic_function), &
    intrinsic_entry('bessel_yn', generic_function), &
    intrinsic_entry('bge', generic_function), intrinsic_entry('bgt', generic_function), &
    intrinsic_entry('bit_size', generic_function), intrinsic_entry('ble', generic_function), &
    intrinsic_entry('blt', generic_function), intrinsic_entry('btest', generic_function), &
    intrinsic_entry('c_associated', c_procedure), intrinsic_entry('c_f_pointer', c_procedure), &
    intrinsic_entry('c_f_procpointer', c_procedure), intrinsic_entry('c_funloc', c_procedure), &
    intrinsic_entry('c_loc', c_procedure), intrinsic_entry('c_sizeof', c_procedure), &
    intrinsic_entry('chdir', other_callable), intrinsic_entry('chmod', other_callable), &
    intrinsic_entry('co_broadcast', generic_subroutine), &
    intrinsic_entry('co_max', generic_subroutine), intrinsic_entry('co_min', generic_subroutine), &
    intrinsic_entry('co_reduce', generic_subroutine), intrinsic_entry('co_sum', generic_subroutine), &
    intrinsic_entry('command_argument_count', generic_function), intrinsic_entry('compiler_options', environment_procedure), &
    intrinsic_entry('compiler_version', environment_procedure), intrinsic_entry('complex', other_callable), &
    intrinsic_entry('cotan', other_callable), intrinsic_entry('cotand', other_callable), &
    intrinsic_entry('cpu_time', generic_subroutine), &
    intrinsic_entry('cshift', generic_function), intrinsic_entry('ctime', other_callable), &
    intrinsic_entry('date_and_time', generic_subroutine), &
    intrinsic_entry('dcmplx', other_callable), intrinsic_entry('deallocate', other_callable), &
    intrinsic_entry('digits', generic_function), &
    intrinsic_entry('dot_product', generic_function), &
    intrinsic_entry('dreal', other_callable), intrinsic_entry('dshiftl', generic_function), &
    intrinsic_entry('dshiftr', generic_function), intrinsic_entry('dtime', other_callable), &
    intrinsic_entry('eoshift', generic_function), intrinsic_entry('epsilon', generic_function), &
    intrinsic_entry('etime', other_callable), &
    intrinsic_entry('event_query', generic_subroutine), intrinsic_entry('execute_command_line', generic_subroutine), &
    intrinsic_entry('exit', other_callable), &
    intrinsic_entry('extends_type_of', generic_function), &
    intrinsic_entry('fdate', other_callable), intrinsic_entry('fget', other_callable), &
    intrinsic_entry('fgetc', other_callable), intrinsic_entry('findloc', generic_function), &
    intrinsic_entry('float', specific_function), &
    intrinsic_entry('flush', other_callable), intrinsic_entry('fnum', other_callable), &
    intrinsic_entry('fput', other_callable), intrinsic_entry('fputc', other_callable), &
    intrinsic_entry('free', other_callable), &
    intrinsic_entry('fseek', other_callable), intrinsic_entry('fstat', other_callable), &
    intrinsic_entry('ftell', other_callable), &
    intrinsic_entry('gerror', other_callable), intrinsic_entry('get_command', generic_subroutine), &
    intrinsic_entry('get_command_argument', generic_subroutine), intrinsic_entry('get_environment_variable', generic_subroutine), &
    intrinsic_entry('getarg', other_callable), intrinsic_entry('getcwd', other_callable), &
    intrinsic_entry('getenv', other_callable), intrinsic_entry('getgid', other_callable), &
    intrinsic_entry('getlog', other_callable), intrinsic_entry('getpid', other_callable), &
    intrinsic_entry('getuid', other_callable), intrinsic_entry('gmtime', other_callable), &
    intrinsic_entry('hostnm', other_callable), &
    intrinsic_entry('iall', generic_function), intrinsic_entry('iand', generic_function), &
    intrinsic_entry('iany', generic_function), intrinsic_entry('iargc', other_callable), &
    intrinsic_entry('ibclr', generic_function), intrinsic_entry('ibits', generic_function), &
    intrinsic_entry('ibset', generic_function), &
    intrinsic_entry('idate', other_callable), intrinsic_entry('ieor', generic_function), &
    intrinsic_entry('ierrno', other_callable), &
    intrinsic_entry('int2', other_callable), intrinsic_entry('int8', other_callable), &
    intrinsic_entry('ior', generic_function), intrinsic_entry('iparity', generic_function), &
    intrinsic_entry('irand', other_callable), intrinsic_entry('is_contiguous', generic_function), &
    intrinsic_entry('is_iostat_end', generic_function), intrinsic_entry('is_iostat_eor', generic_function), &
    intrinsic_entry('isatty', other_callable), intrinsic_entry('ishft', generic_function), &
    intrinsic_entry('ishftc', generic_function), intrinsic_entry('isnan', other_callable), &
    intrinsic_entry('itime', other_callable), intrinsic_entry('kill', other_callable), &
    intrinsic_entry('leadz', generic_function), intrinsic_entry('link', other_callable), &
    intrinsic_entry('lnblnk', other_callable), intrinsic_entry('loc', other_callable), &
    intrinsic_entry('long', other_callable), intrinsic_entry('lshift', other_callable), &
    intrinsic_entry('lstat', other_callable), intrinsic_entry('ltime', other_callable), &
    intrinsic_entry('malloc', other_callable), intrinsic_entry('maskl', generic_function), &
    intrinsic_entry('maskr', generic_function), intrinsic_entry('matmul', generic_function), &
    intrinsic_entry('maxexponent', generic_function), intrinsic_entry('maxloc', generic_function), &
    intrinsic_entry('mclock', other_callable), &
    intrinsic_entry('mclock8', other_callable), intrinsic_entry('merge', generic_function), &
    intrinsic_entry('merge_bits', generic_function), intrinsic_entry('minexponent', generic_function), &
    intrinsic_entry('minloc', generic_function), &
    intrinsic_entry('move_alloc', generic_subroutine), intrinsic_entry('mvbits', generic_subroutine), &
    intrinsic_entry('new_line', generic_function), &
    intrinsic_entry('norm2', generic_function), &
    intrinsic_entry('not', generic_function), intrinsic_entry('or', other_callable), &
    intrinsic_entry('pack', generic_function), intrinsic_entry('parity', generic_function), &
    intrinsic_entry('perror', other_callable), intrinsic_entry('popcnt', generic_function), &
    intrinsic_entry('poppar', generic_function), intrinsic_entry('precision', generic_function), &
    intrinsic_entry('radix', generic_function), &
    intrinsic_entry('ran', other_callable), intrinsic_entry('rand', other_callable), &
    intrinsic_entry('random_init', generic_subroutine), intrinsic_entry('random_number', generic_subroutine), &
    intrinsic_entry('random_seed', generic_subroutine), intrinsic_entry('range', generic_function), &
    intrinsic_entry('rename', other_callable), &
    intrinsic_entry('rshift', other_callable), &
    intrinsic_entry('same_type_as', generic_function), &
    intrinsic_entry('secnds', other_callable), &
    intrinsic_entry('second', other_callable), &
    intrinsic_entry('shifta', generic_function), intrinsic_entry('shiftl', generic_function), &
    intrinsic_entry('shiftr', generic_function), &
    intrinsic_entry('signal', other_callable), &
    intrinsic_entry('sizeof', other_callable), intrinsic_entry('sleep', other_callable), &
    intrinsic_entry('spread', generic_function), &
    intrinsic_entry('srand', other_callable), intrinsic_entry('stat', other_callable), &
    intrinsic_entry('storage_size', generic_function), &
    intrinsic_entry('symlnk', other_callable), intrinsic_entry('system', other_callable), &
    intrinsic_entry('system_clock', generic_subroutine), &
    intrinsic_entry('time', other_callable), intrinsic_entry('time8', other_callable), &
    intrinsic_entry('tiny', generic_function), intrinsic_entry('trailz', generic_function), &
    intrinsic_entry('transfer', generic_function), intrinsic_entry('transpose', generic_function), &
    intrinsic_entry('ttynam', other_callable), &
    intrinsic_entry('umask', other_callable), intrinsic_entry('unlink', other_callable), &
    intrinsic_entry('unpack', generic_function), &
    intrinsic_entry('xor', other_callable)]
