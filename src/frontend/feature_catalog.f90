! Static language history shared by standards checks and shell completion.
module feature_catalog
    implicit none
    private
    public :: language_profile, feature, catalog, standard_labels, standard_years

    character(5), parameter :: standard_labels(*)=[character(5)::'f66','f77','f90','f95','f2003','f2008','f2018','f2023']
    integer, parameter :: standard_years(size(standard_labels))=[1966,1977,1990,1995,2003,2008,2018,2023]

    type feature
        character(24) :: name
        integer :: introduced,obsolescent=0,deleted=0
    end type
    ! Sources and scope of each group: docs/grammar.rst.
    type(feature), parameter :: catalog(*)=[ &
        feature('pause',1966,1990,1995),feature('assign',1966,1990,1995), &
        feature('assigned-goto',1966,1990,1995),feature('arithmetic-if',1966,1990,2018), &
        feature('nonblock-do',1966,1990,2018),feature('label-do',1966,2018), &
        feature('computed-goto',1966,1995),feature('fixed-form',1966,1995), &
        feature('common',1966,2018),feature('equivalence',1966,2018),feature('block-data',1966,2018), &
        feature('character-star',1977,1995),feature('entry',1977,2008), &
        feature('free-form',1990),feature('where',1990),feature('select-case',1990),feature('module',1990), &
        feature('forall',1995,2018),feature('associate',2003),feature('select-type',2003), &
        feature('enum',2003),feature('flush',2003),feature('wait',2003), &
        feature('do-concurrent',2008),feature('typed-forall',2008),feature('block',2008), &
        feature('submodule',2008),feature('critical',2008),feature('error-stop',2008), &
        feature('sync-all',2008),feature('sync-images',2008),feature('sync-memory',2008), &
        feature('lock',2008),feature('unlock',2008), &
        feature('locality',2018),feature('select-rank',2018),feature('change-team',2018), &
        feature('form-team',2018),feature('sync-team',2018),feature('event-post',2018), &
        feature('event-wait',2018),feature('fail-image',2018),feature('quiet',2018), &
        feature('conditional',2023), &
        feature('reduce-locality',2023),feature('notify-wait',2023),feature('enumeration',2023), &
        feature('typeof',2023),feature('classof',2023), &
        feature('long-name',2003),feature('boz-literal',1990),feature('literal-kind',1990), &
        feature('image-selector',2008),feature('image-stat',2018),feature('image-team',2018), &
        feature('image-team-number',2018),feature('image-notify',2023),feature('multiple-subscript',2023), &
        feature('coarray-spec',2008),feature('allocate-coarray',2008), &
        feature('format-h',1966,1990,1995),feature('unlimited-format',2008),feature('format-ex',2018), &
        feature('format-at',2023),feature('format-leading-zero',2023),feature('typed-data-index',2018), &
        feature('consecutive-operators',0)]

    type language_profile
        private
        integer :: year=2023
        integer :: override(size(catalog))=0
    contains
        procedure :: select_standard
        procedure :: set_feature
        procedure :: status
        procedure :: permits
    end type
contains
    subroutine select_standard(self,name,ok)
        class(language_profile), intent(inout) :: self
        character(*), intent(in) :: name
        logical, intent(out) :: ok
        integer :: i
        ok=.false.
        do i=1,size(standard_labels)
            if (name/=standard_labels(i)) cycle
            self%year=standard_years(i)
            ok=.true.
            return
        end do
    end subroutine

    subroutine set_feature(self,name,enabled,ok)
        class(language_profile), intent(inout) :: self
        character(*), intent(in) :: name
        logical, intent(in) :: enabled
        logical, intent(out) :: ok
        integer :: i
        ok=.false.
        do i=1,size(catalog)
            if (catalog(i)%name/=name) cycle
            self%override(i)=merge(1,-1,enabled)
            ok=.true.
            return
        end do
    end subroutine

    function status(self,id) result(label)
        class(language_profile), intent(in) :: self
        integer, intent(in) :: id
        character(16) :: label
        type(feature) :: f
        f=catalog(id)
        label='standard'
        if (f%introduced==0) label='extension'
        if (self%year<f%introduced) label='not-introduced'
        if (f%obsolescent/=0.and.self%year>=f%obsolescent) label='obsolescent'
        if (f%deleted/=0.and.self%year>=f%deleted) label='deleted'
    end function

    logical function permits(self,id)
        class(language_profile), intent(in) :: self
        integer, intent(in) :: id
        if (self%override(id)/=0) then
            permits=self%override(id)>0
        else
            permits=catalog(id)%introduced/=0.and.self%year>=catalog(id)%introduced.and. &
                (catalog(id)%deleted==0.or.self%year<catalog(id)%deleted)
        end if
    end function

end module feature_catalog
