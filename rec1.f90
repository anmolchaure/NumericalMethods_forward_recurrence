module recurrence
    use types
    implicit none

    contains

    subroutine single_precision(nmax)
        integer, intent(in) :: nmax
        real(rskind), allocatable :: res(:)
        real(rskind) :: In
        integer :: n

        allocate(res(0:nmax))
        In = 1.0_rskind - exp(-1.0_rskind)
        res(0) = In

        inner: do n = 1, nmax
            In = n * In - exp(-1.0_rskind)
            print *,"nmax is", n, In
            res(n) = In
            if (In <= 0.0_rskind .or. In >= res(n-1)) then
                print *, 'crashed at n = ', n
                exit inner
            end if
        end do inner

        deallocate(res)

    end subroutine single_precision


    subroutine double_precision(nmax)
        integer, intent(in) :: nmax
        real(rdkind), allocatable :: res(:)
        real(rdkind) :: In
        integer :: n

        allocate(res(0:nmax))
        In = 1.0_rdkind - exp(-1.0_rdkind)
        res(0) = In

        inner: do n = 1, nmax
            In = n * In - exp(-1.0_rdkind)
            print *, "nmax is", n, In
            res(n) = In
            if (In <= 0.0_rdkind .or. In >= res(n-1)) then
                print *, 'crashed at n = ', n
                exit inner
            end if
        end do inner

        deallocate(res)

    end subroutine double_precision


    subroutine quad_precision(nmax)
        integer, intent(in) :: nmax
        real(rqkind), allocatable :: res(:)
        real(rqkind) :: In
        integer :: n

        allocate(res(0:nmax))
        In = 1.0_rqkind - exp(-1.0_rqkind)
        res(0) = In

        inner: do n = 1, nmax
            In = n * In - exp(-1.0_rqkind)
            print *, "nmax is", n, In
            res(n) = In
            if (In <= 0.0_rqkind .or. In >= res(n-1)) then
                print *, 'crashed at n = ', n
                exit inner
            end if
        end do inner

        deallocate(res)

    end subroutine quad_precision

end module recurrence
