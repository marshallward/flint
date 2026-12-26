! Each station stores four readings, indexed from midnight.
module readings
    implicit none
    private
    public :: station, daily_mean

    type station
        real :: temperature(0:3)
    end type
contains
    pure real function daily_mean(site) result(average)
        type(station), intent(in) :: site
        average = sum(site%temperature) / size(site%temperature)
    end function
end module
