! Compile separately with the application compiler and target flags.
program processor_probe
    use iso_fortran_env, only: int8,int16,int32,int64,real32,real64,real128
    use iso_c_binding, only: c_int,c_float,c_double,c_bool,c_char,c_int32_t,c_int64_t,c_size_t,c_long
    use iso_c_binding, only: c_int8_t,c_int16_t,c_signed_char,c_short,c_long_long,c_float_complex, &
        c_double_complex,c_long_double,c_long_double_complex,c_intptr_t,c_ptrdiff_t,c_intmax_t, &
        c_int_least8_t,c_int_least16_t,c_int_least32_t,c_int_least64_t, &
        c_int_fast8_t,c_int_fast16_t,c_int_fast32_t,c_int_fast64_t
    implicit none
    integer :: p,k,next,lo,hi,mid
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
    call emit('c_int8_t',c_int8_t)
    call emit('c_int16_t',c_int16_t)
    call emit('c_signed_char',c_signed_char)
    call emit('c_short',c_short)
    call emit('c_long_long',c_long_long)
    call emit('c_float_complex',c_float_complex)
    call emit('c_double_complex',c_double_complex)
    call emit('c_long_double',c_long_double)
    call emit('c_long_double_complex',c_long_double_complex)
    call emit('c_intptr_t',c_intptr_t)
    call emit('c_ptrdiff_t',c_ptrdiff_t)
    call emit('c_intmax_t',c_intmax_t)
    call emit('c_int_least8_t',c_int_least8_t)
    call emit('c_int_least16_t',c_int_least16_t)
    call emit('c_int_least32_t',c_int_least32_t)
    call emit('c_int_least64_t',c_int_least64_t)
    call emit('c_int_fast8_t',c_int_fast8_t)
    call emit('c_int_fast16_t',c_int_fast16_t)
    call emit('c_int_fast32_t',c_int_fast32_t)
    call emit('c_int_fast64_t',c_int_fast64_t)
    call emit('ascii',selected_char_kind('ASCII'))
    call emit('iso_10646',selected_char_kind('ISO_10646'))
    ! Discover boundaries without declaring variables of unsupported
    ! kinds. Record binary real kinds in increasing precision order.
    k=selected_int_kind(0)
    do p=1,1024
        if (k<=0) exit
        next=selected_int_kind(p)
        if (next/=k) write(*,'(a,i0,a,i0)') 'integer_',p-1,' = ',k
        k=next
    end do
    k=selected_real_kind(0,radix=2)
    do p=1,1024
        if (k<=0) exit
        next=selected_real_kind(p,radix=2)
        if (next==k) cycle
        lo=0
        hi=1000000
        do while(hi-lo>1)
            mid=(lo+hi)/2
            if (selected_real_kind(p-1,mid,2)==k) then
                lo=mid
            else
                hi=mid
            end if
        end do
        write(*,'(a,i0,a,i0,a,i0)') 'real_',p-1,'_',lo,' = ',k
        k=next
    end do
contains
    subroutine emit(key,value)
        character(*), intent(in) :: key
        integer, intent(in) :: value
        if (value>0) write(*,'(a,i0)') key//' = ',value
    end subroutine
end program
