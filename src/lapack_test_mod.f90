module lapack_test_mod
    implicit none
    private

    public :: run_lapack_test

    interface
     subroutine DGELS(TRANS, M, N, NRHS, A, LDA, B, LDB, WORK, LWORK, INFO)
        implicit none
        character          :: TRANS
        integer            :: INFO, LDA, LDB, LWORK, M, N, NRHS
        double precision, dimension(LDA, *) :: A
        double precision, dimension(LDB, *) :: B
        double precision, dimension(*)      :: WORK
     end subroutine DGELS
    end interface

contains
    subroutine run_lapack_test
        implicit none

        integer, parameter :: m = 2, n = 2, nrhs = 1
        real(8) :: A(m, n)
        real(8) :: B(m, nrhs)

        integer, parameter :: lwork = 2 * m * n + m + n
        real(8) :: work(lwork)
        integer :: info

        A(1, 1) = 1.0D0
        A(2, 1) = 1.0D0
        A(1, 2) = 1.0D0
        A(2, 2) = 2.0D0

        B(1, 1) = 3.0D0
        B(2, 1) = 5.0D0

        call DGELS('N', m, n, nrhs, A, m, B, m, work, lwork, info)

        if (info == 0) then
            print *, "DGELS call was successful"
            print *, "Solution is:"
            print *, "x(1) = ", B(1, 1)
            print *, "x(2) = ", B(2, 1)
        else
            print *, "DGELS failed with info code: ", info
        end if

    end subroutine run_lapack_test
end module lapack_test_mod