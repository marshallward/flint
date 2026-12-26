! View-independent evidence. No syntax, symbol tables or evaluator dependencies.
module array_characteristics
    use iso_fortran_env, only: int64
    implicit none
    private
    integer, parameter, public :: unknown_bound=-huge(0)
    type, public :: array_info
        integer :: rank=-1,corank=0,constraint=0
        integer :: lower(15)=unknown_bound,extent(15)=-1
        ! -1 unknown; scalar constants use value(1), vectors use :count.
        integer :: count=-1,value(15)=unknown_bound
    end type
    public :: trip_count
contains
    ! Inclusive integer progression shared by sections and implied DOs.
    ! The caller diagnoses a prohibited zero step in its own context.
    pure integer function trip_count(first,last,step) result(n)
        integer, intent(in) :: first,last,step
        integer(int64) :: distance
        n=-1
        if (first==unknown_bound.or.last==unknown_bound.or.step==unknown_bound.or.step==0) return
        distance=int(last,int64)-first
        if ((step>0.and.distance<0).or.(step<0.and.distance>0)) then
            n=0
        else if (distance/step<huge(n)) then
            n=int(distance/step)+1
        end if
    end function
end module
