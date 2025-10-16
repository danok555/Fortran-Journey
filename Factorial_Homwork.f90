program Factorial_Overflow
    implicit none

    ! Use named kinds for clarity
    integer, parameter :: sp = selected_real_kind(6)  ! single precision
    integer :: n, fact, prev_fact
    real(sp) :: small, big, sum

    ! Integer overflow check

    print *, "=== Integer Overflow ==="
    print *, "   n         factorial"

    fact = 1
    do n = 1, 50
        prev_fact = fact
        fact = fact * n

        print '(I4, T15, I15)', n, fact

        if (fact < prev_fact) then
            print *, "Overflow detected at n =", n
            exit
        end if
    end do

    ! Floating-point precision loss

    print *, ""
    print *, "=== Loss of Significance in Floating-Point Addition ==="
    print *, "   small           big            sum"

    big = 1.0_sp
    small = 1.0_sp

    do n = 1, 1000
        sum = big + small
        print '(E12.5, 3X, E12.5, 3X, E12.5)', small, big, sum

        if (sum == big) then
            print *, "Loss of significance detected at step:", n
            exit
        end if

        small = small / 2.0_sp
    end do

end program Factorial_Overflow
