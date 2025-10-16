program Significance_Loss
    implicit none

    ! double precision
    real(kind=8) :: small, big, summ
    integer :: i

    ! Initialize values
    big = 5.0d0
    small = 5.0d0

    ! Print header
    print *, "=== Loss of Significance in Double Precision ==="
    print *, "     small               big                sum"

    ! Loop to test when small stops affecting the sum
    do i = 1, 1000
        summ = big + small

        print '(E20.12, 3X, E20.12, 3X, E20.12)', small, big, summ

        if (summ == big) then
            print *, ">> Addition has no effect at step:", i
            exit
        end if

        small = small / 2.0d0
    end do

end program Significance_Loss
