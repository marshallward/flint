program report
    use readings, only: station, mean => daily_mean
    use network, only: compare_neighbor
    implicit none
    type(station) :: site
    real :: average, delta

    site%temperature = [8.0, 12.0, 16.0, 12.0] + (this_image() - 1)
    average = mean(site)
    call compare_neighbor(average, delta)
    print '(i0,2f8.2)', this_image(), average, delta
end program
