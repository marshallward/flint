! Expanded source listings and language profile reports.
module tag_reports
    use flint_processor, only: processor_model, gfortran_model
    use iso_fortran_env, only: output_unit
    use syntax, only: statement, classify
    use flint_semantics, only: analysis_file
    use flint_standards, only: language_profile, catalog, feature
    use flint_statements, only: stmt_label
    use json_output, only: quoted
    use semantic_views, only: semantic_source
    use inclusion, only: compose_includes, include_policy, source_locations
    use preprocessing, only: options
    implicit none
    private
    public :: tag_options, tag_expanded, list_features, report_feature

    type, extends(include_policy) :: all_headers
    contains
        procedure :: owned => include_all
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
contains
    logical function include_all(self,name)
        class(all_headers), intent(in) :: self
        character(*), intent(in) :: name
        include_all=.true.
    end function

    ! A composed view has its own occurrence numbering. Display the
    ! origin of each statement, never a synthetic byte range for edits.
    subroutine tag_expanded(json,settings,path,file,config,ok)
        logical, intent(in) :: json
        type(tag_options), intent(in) :: settings
        character(*), intent(in) :: path
        type(analysis_file), target, intent(inout) :: file
        type(options), intent(in) :: config
        logical, intent(out) :: ok
        type(all_headers) :: policy
        type(source_locations) :: locations
        type(semantic_source), pointer :: v
        type(statement), allocatable :: items(:)
        character(:), allocatable :: origin,word
        integer :: s,t,a,b,line
        call compose_includes(path,file%source,config,policy,file%joined,ok,locations)
        if (.not.ok) return
        v=>file%source%index%view
        if (allocated(file%joined%stmt)) v=>file%joined
        call classify(v%text,v%lo,v%hi,v%hash,v%stmt,v%units,items)
        do s=1,size(v%stmt)-1
            a=v%stmt(s)+1
            b=v%stmt(s+1)
            if (a>b) cycle
            call locations%locate(v%source_lo(a),origin,line)
            if (line<settings%first.or.line>settings%last) cycle
            if (json) then
                write(output_unit,'(a,i0,a,i0,a)',advance='no') '{"driver":'//quoted(path)//',"path":'//quoted(origin)// &
                    ',"line":',line,',"statement":',s,',"kind":"'//trim(stmt_label(items(s)%kind))//'","tokens":['
            else
                write(output_unit,'(a,i0,a)',advance='no') origin//':',line,':'
            end if
            do t=a,b
                word=transfer(v%text(v%lo(t)+1:v%hi(t)),repeat(' ',v%hi(t)-v%lo(t)))
                if (json) then
                    if (t>a) write(output_unit,'(a)',advance='no') ','
                    write(output_unit,'(a)',advance='no') quoted(word)
                else
                    write(output_unit,'(a)',advance='no') ' '//word
                end if
            end do
            if (json) write(output_unit,'(a)',advance='no') ']}'
            write(output_unit,'()')
        end do
    end subroutine

    subroutine list_features(json,profile)
        logical, intent(in) :: json
        type(language_profile), intent(in) :: profile
        integer :: id
        do id=1,size(catalog)
            if (json) write(output_unit,'(a)',advance='no') '{'
            call report_feature(json,profile,id)
        end do
    end subroutine

    subroutine report_feature(json,profile,id)
        logical, intent(in) :: json
        type(language_profile), intent(in) :: profile
        integer, intent(in) :: id
        type(feature) :: f
        logical :: allowed
        character(16) :: status
        f=catalog(id)
        allowed=profile%permits(id)
        status=profile%status(id)
        if (json) then
            write(output_unit,'(a)',advance='no') '"feature":"'//trim(f%name)//'","status":"'//trim(status)//'"'
            if (f%introduced/=0) write(output_unit,'(a,i0)',advance='no') ',"introduced":',f%introduced
            if (f%obsolescent/=0) write(output_unit,'(a,i0)',advance='no') ',"obsolescent":',f%obsolescent
            if (f%deleted/=0) write(output_unit,'(a,i0)',advance='no') ',"deleted":',f%deleted
            write(output_unit,'(a)') ',"allowed":'//trim(merge('true ','false',allowed))//'}'
        else
            write(output_unit,'(a)',advance='no') trim(f%name)//' ('//trim(status)
            if (f%introduced/=0) write(output_unit,'(a,i0)',advance='no') '; introduced ',f%introduced
            if (f%obsolescent/=0) write(output_unit,'(a,i0)',advance='no') ', obsolescent ',f%obsolescent
            if (f%deleted/=0) write(output_unit,'(a,i0)',advance='no') ', deleted ',f%deleted
            print '(a)',trim(merge('): allowed ','): disabled',allowed))
        end if
    end subroutine
end module tag_reports
