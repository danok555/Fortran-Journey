program overflow_fact_comb
    implicit none

    integer(kind=4) :: fact4 = 1
    integer(kind=8) :: fact8 = 1
    integer :: n
    logical :: overflow4 = .false., overflow8 = .false.

    print*, " n   fact4                 fact8"

    do n = 1, 50
        if (n > 1) then
            if (.not. overflow4) then
                if (fact4 > huge(fact4) / n) then
                    overflow4 = .true.
                    print*, "Overflow fact4 at n =", n
                else
                    fact4 = fact4 * n
                end if
            end if

            if (.not. overflow8) then
                if (fact8 > huge(fact8) / n) then
                    overflow8 = .true.
                    print*, "Overflow fact8 at n =", n
                else
                    fact8 = fact8 * n
                end if
            end if
        end if

        if (.not. overflow4 .and. .not. overflow8) then
            print*, n, fact4, fact8
        else if (.not. overflow4 .and. overflow8) then
            print*, n, fact4, "overflow8"
        else if (overflow4 .and. .not. overflow8) then
            print*, n, "overflow4", fact8
        else
            print*, n, "overflow4", "overflow8"
        end if

        if (overflow4 .and. overflow8) exit
    end do

end program overflow_fact_comb