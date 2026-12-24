! Compile separately with the application compiler and target flags.
program processor_probe
    use iso_fortran_env, only: int8,int16,int32,int64,real32,real64,real128
    use iso_c_binding, only: c_int,c_float,c_double,c_bool,c_char,c_int32_t,c_int64_t,c_size_t,c_long
    implicit none
    call emit('default_integer',kind(0))
    call emit('default_logical',kind(.true.))
    call emit('default_real',kind(0.))
    call emit('double_precision',kind(0.d0))
    call emit('default_character',kind('a'))
    call emit('int8',int8)
    call emit('int16',int16)
    call emit('int32',int32)
    call emit('int64',int64)
    call emit('real32',real32)
    call emit('real64',real64)
    call emit('real128',real128)
    call emit('c_int',c_int)
    call emit('c_float',c_float)
    call emit('c_double',c_double)
    call emit('c_bool',c_bool)
    call emit('c_char',c_char)
    call emit('c_int32_t',c_int32_t)
    call emit('c_int64_t',c_int64_t)
    call emit('c_size_t',c_size_t)
    call emit('c_long',c_long)
contains
    subroutine emit(key,value)
        character(*), intent(in) :: key
        integer, intent(in) :: value
        if (value>0) write(*,'(a,i0)') key//' = ',value
    end subroutine
end program
