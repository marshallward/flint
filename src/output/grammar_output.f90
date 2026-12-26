! Render statement forms and direct grammar inquiries in tag JSON.
module grammar_output
    use iso_fortran_env, only: output_unit
    use json_output, only: quoted, field, number
    use flint_semantics, only: semantic_index, statement_form, scope_parts, array_spec, format_spec, header_spec
    use flint_semantics, only: format_label
    use expression_regions, only: region_list
    implicit none
    private
    public :: show_coshapes, show_control
    public :: show_grammar, show_shape, show_format, show_header
contains
    subroutine show_grammar(idx,s,main,statement_limit)
        type(semantic_index), intent(in) :: idx
        integer, intent(in) :: s,main,statement_limit
        type(statement_form) :: f
        integer :: k
        call idx%form(s,f)
        if (f%rule/=0.or.f%link%opening/=0) then
            write(output_unit,'(a)',advance='no') ',"grammar":{"parts":['
            do k=1,f%count
                if (k>1) write(output_unit,'(a)',advance='no') ','
                associate(part=>f%parts(k))
                    write(output_unit,'(a)',advance='no') '{"role":"'//trim(part%role)//'"'
                    call number('rule',part%rule)
                    call field('tokens',part%tokens)
                    call field('value',part%value)
                    write(output_unit,'(a)',advance='no') '}'
                end associate
            end do
            write(output_unit,'(a)',advance='no') ']'
            if (f%rule/=0) write(output_unit,'(a)',advance='no') ',"complete":'//trim(merge('true ','false',f%complete))
            call number('rule',f%rule)
            call number('opening',merge(-main,f%link%opening,f%link%opening>=statement_limit))
            call number('closing',f%link%closing)
            call number('name_token',f%link%name)
            call number('end_name_token',f%link%end_name)
            call number('target',f%link%target)
            if (.not.f%link%matches) write(output_unit,'(a)',advance='no') ',"matches":false'
            write(output_unit,'(a)',advance='no') '}'
        end if
        if (main==s.and.idx%items(s)%opens) then
            call show_parts(idx,idx%items(s)%scope,'implicit_program_parts')
        else if (main==s) then
            call show_parts(idx,idx%items(s)%scope,'scope_parts')
        end if
        call show_parts(idx,s,'scope_parts')
    end subroutine

    subroutine show_parts(idx,opening,key)
        type(semantic_index), intent(in) :: idx
        integer, intent(in) :: opening
        character(*), intent(in) :: key
        type(scope_parts) :: layout
        if (idx%items(opening)%closing==0) return
        call idx%parts(opening,layout)
        if (layout%opening==0) return
        write(output_unit,'(a)',advance='no') ',"'//key//'":{"complete":'//trim(merge('true ','false',layout%complete))
        if (layout%ambiguous) write(output_unit,'(a)',advance='no') ',"ambiguous":true'
        call field('specification',layout%specification)
        call field('implicit_part',layout%implicit_part)
        call field('execution',layout%execution)
        call field('subprograms',layout%subprograms)
        call field('components',layout%components)
        call field('bindings',layout%bindings)
        call field('interfaces',layout%interfaces)
        call number('contains_token',layout%contains_token)
        call number('subprogram_rule',layout%subprogram_rule)
        write(output_unit,'(a)',advance='no') '}'
    end subroutine

    subroutine show_shape(idx,s,k)
        type(semantic_index), intent(in) :: idx
        integer, intent(in) :: s
        integer, intent(in) :: k
        type(array_spec) :: spec
        integer :: j
        call idx%shape(s,k,spec)
        if (spec%tokens%first==0) return
        write(output_unit,'(a)',advance='no') ',"shape":{"complete":'//trim(merge('true ','false',spec%complete))
        call field('tokens',spec%tokens)
        call number('rule',spec%rule)
        call number('vector_rule',spec%vector_rule)
        write(output_unit,'(a)',advance='no') ',"dimensions":['
        if (spec%complete) then
            do j=1,size(spec%dims)
                if (j>1) write(output_unit,'(a)',advance='no') ','
                associate(d=>spec%dims(j))
                    write(output_unit,'(a,i0)',advance='no') '{"rule":',d%rule
                    call field('lower',d%lower)
                    call field('upper',d%upper)
                    call number('colon',d%colon)
                    call number('star',d%star)
                    write(output_unit,'(a)',advance='no') '}'
                end associate
            end do
        end if
        write(output_unit,'(a)',advance='no') ']}'
    end subroutine

    subroutine show_header(idx,s)
        type(semantic_index), intent(in) :: idx
        integer, intent(in) :: s
        type(header_spec) :: h
        call idx%header(s,h)
        if (h%rule==0) return
        write(output_unit,'(a,i0,a)',advance='no') ',"header":{"rule":',h%rule, &
            ',"complete":'//trim(merge('true ','false',h%complete))
        if (h%candidate) write(output_unit,'(a)',advance='no') ',"candidate":true'
        if (h%elemental) write(output_unit,'(a)',advance='no') ',"elemental":true'
        if (h%name/=0) write(output_unit,'(a,i0)',advance='no') ',"name_token":',h%name
        if (h%result_name/=0) write(output_unit,'(a,i0)',advance='no') ',"result_token":',h%result_name
        if (h%ancestor/=0) write(output_unit,'(a,i0)',advance='no') ',"ancestor_token":',h%ancestor
        if (h%parent/=0) write(output_unit,'(a,i0)',advance='no') ',"parent_token":',h%parent
        call field('prefix',h%prefix)
        call field('result_type',h%result_type)
        call field('arguments',h%arguments)
        call field('binding',h%binding)
        call field('bind_name',h%bind_name)
        call field('generic',h%generic)
        call field('body',h%body)
        write(output_unit,'(a)',advance='no') '}'
    end subroutine

    subroutine show_format(idx,s)
        type(semantic_index), intent(in) :: idx
        integer, intent(in) :: s
        type(format_spec) :: f
        integer :: k
        call idx%format(s,f)
        write(output_unit,'(a)',advance='no') ',"format":{"complete":'//trim(merge('true ','false',f%complete))
        if (.not.f%complete) then
            write(output_unit,'(a,i0,a)',advance='no') ',"error":',f%error,'}'
            return
        end if
        write(output_unit,'(a,i0,a)',advance='no') ',"text":'//quoted(f%text)//',"first_token":',f%first_token,',"starts":['
        do k=1,size(f%starts)
            if (k>1) write(output_unit,'(a)',advance='no') ','
            write(output_unit,'(i0)',advance='no') f%starts(k)
        end do
        write(output_unit,'(a)',advance='no') '],"items":['
        do k=1,f%count
            if (k>1) write(output_unit,'(a)',advance='no') ','
            associate(d=>f%items(k))
                write(output_unit,'(a,i0,a,i0,a,i0,a,i0,a)',advance='no') '{"code":"'//trim(format_label(d%code))// &
                    '","rule":',d%rule,',"parent":',d%parent,',"chars":[',d%chars%first,',',d%chars%last,']'
                call field('repeat',d%repeat)
                call field('width',d%width)
                call field('digits',d%digits)
                call field('exponent',d%exponent)
                call field('parameter',d%parameter)
                call field('string',d%string)
                call field('values',d%values)
                write(output_unit,'(a)',advance='no') '}'
            end associate
        end do
        write(output_unit,'(a)',advance='no') ']}'
    end subroutine

    subroutine show_coshapes(regions)
        type(region_list), intent(in) :: regions
        integer :: i,j
        write(output_unit,'(a)',advance='no') ',"coshapes":['
        do i=1,regions%ncoshapes
            if (i>1) write(output_unit,'(a)',advance='no') ','
            associate(c=>regions%coshapes(i))
                write(output_unit,'(a,i0,a,i0)',advance='no') '{"first":',c%tokens%first,',"last":',c%tokens%last
                if (.not.c%complete) then
                    write(output_unit,'(a)',advance='no') ',"complete":false}'
                    cycle
                end if
                write(output_unit,'(a,i0,a)',advance='no') ',"complete":true,"corank":',c%corank, &
                    ',"deferred":'//trim(merge('true ','false',c%deferred))//',"bounds":['
                do j=1,c%corank
                    if (j>1) write(output_unit,'(a)',advance='no') ','
                    associate(d=>c%bounds(j))
                        write(output_unit,'(a,i0)',advance='no') '{"dimension":',j
                        if (d%colon/=0) write(output_unit,'(a,i0)',advance='no') ',"colon":',d%colon
                        if (d%star/=0) write(output_unit,'(a,i0)',advance='no') ',"star":',d%star
                        if (d%lower%first/=0) write(output_unit,'(a,i0,a,i0,a)',advance='no') &
                            ',"lower":[',d%lower%first,',',d%lower%last,']'
                        if (d%upper%first/=0) write(output_unit,'(a,i0,a,i0,a)',advance='no') &
                            ',"upper":[',d%upper%first,',',d%upper%last,']'
                        write(output_unit,'(a)',advance='no') '}'
                    end associate
                end do
                write(output_unit,'(a)',advance='no') ']}'
            end associate
        end do
        write(output_unit,'(a)',advance='no') ']'
    end subroutine

    subroutine show_control(regions)
        type(region_list), intent(in) :: regions
        if (regions%image_control/=0) write(output_unit,'(a,i0)',advance='no') ',"image_control_token":',regions%image_control
        if (regions%all_images/=0) write(output_unit,'(a,i0)',advance='no') ',"all_images_token":',regions%all_images
    end subroutine

end module grammar_output
