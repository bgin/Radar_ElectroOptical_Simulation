!===================================================================================85
!---------------------------- DESCRIPTION ------------------------------------------85
!
!          Program name: test_mod_pm_bb_cmplx_sin_signal_c4
!
!          Purpose:
!                       Comprehensive Unit Test Suite for module
!                       mod_pm_bb_cmplx_sin_signal_c4
!
!          Author:
!                       Generated Unit Test Suite
!===================================================================================85

#if 0
    ICC and ifort commands
    icc -c -std=c99 GMS_intrinsics_wrappers.c
    ifort -o test_pm_bb_cmplx_sin_signal_c8_construct -fp-model fast=2 -ftz -O3 -ggdb  -march=skylake-avx512 \
     -fopenmp -qopenmp -fpp -falign-functions=32 -Wall -qopt-report=5  GMS_kinds.f90  GMS_intrinsics_wrappers.o GMS_pm_bb_cmplx_sin_signal_c8.f90 test_pm_bb_cmplx_sin_signal_c8_construct.f90
    -------------------------------------------------------------------------------------------------------------------------------------------------
    ifx -o test_pm_bb_cmplx_sin_signal_c8_construct -fp-model fast=2 -ftz -O3 -fma -fvec-peel-loops -warn all -march=skylake-avx512 -mtune=skylake-avx512 -fopenmp -qopenmp -fpp -falign-functions=32 -qopt-report=3 \ 
     GMS_kinds.f90  GMS_intrinsics_wrappers.o GMS_rand_distributions.f90 GMS_pm_bb_cmplx_sin_signal_c8.f90 test_pm_bb_cmplx_sin_signal_c8_construct.f90

    For assembly only:
    ifort -S  test_pm_bb_cmplx_sin_signal_c8_construct -fp-model fast=2 -ftz -O3 -ggdb  -march=skylake-avx512 \
     -fopenmp -qopenmp -fpp -falign-functions=32 -qopt-report=5 GMS_kinds.f90  GMS_kinds.f90  GMS_intrinsics_wrappers.o GMS_pm_bb_cmplx_sin_signal_c8.f90 test_pm_bb_cmplx_sin_signal_c8_construct.f90
#endif

program test_mod_pm_bb_cmplx_sin_signal_c8
    use mod_kinds, only : i1, i4, i8, dp
    use mod_pm_bb_cmplx_sin_signal_c8
    implicit none

    integer(kind=i4) :: total_tests = 0
    integer(kind=i4) :: passed_tests = 0
    integer(kind=i4) :: failed_tests = 0

    print *, "========================================================================="
    print *, " STARTING UNIT TEST SUITE: mod_pm_bb_cmplx_sin_signal_c8"
    print *, "========================================================================="

    ! 1. Functional / Nominal Execution Tests for all subroutines
    call test_construct_nominal()
    call test_clear_samples_nominal()
    call test_copy_create_nominal()
    call test_copy_assign_nominal()
    call test_show_nominal()
    call test_destroy_nominal()

    ! 2. Input Correctness & Boundary Tests
    call test_input_boundaries_and_values()

    ! 3. Destruction / Negative / State-Corruption & Error-Handling Tests
    call test_destruction_construct()
    call test_destruction_destroy()
    call test_destruction_clear_samples()
    call test_destruction_copy_create()
    call test_destruction_copy_assign()
    call test_destruction_show()
    call test_lifecycle_stress_and_aliasing()

    print *, "========================================================================="
    print *, " UNIT TEST SUMMARY"
    print *, " Total Assertions  : ", total_tests
    print *, " Passed Assertions : ", passed_tests
    print *, " Failed Assertions : ", failed_tests
    print *, "========================================================================="

    if (failed_tests > 0) then
        error stop "ONE OR MORE UNIT TESTS FAILED!"
    end if

contains

    !---------------------------------------------------------------------------
    ! Assertion Helpers
    !---------------------------------------------------------------------------
    subroutine assert_true(cond, test_name, msg)
        logical, intent(in) :: cond
        character(len=*), intent(in) :: test_name
        character(len=*), intent(in) :: msg
        total_tests = total_tests + 1
        if (cond) then
            passed_tests = passed_tests + 1
        else
            failed_tests = failed_tests + 1
            print *, "[FAIL] ", trim(test_name), " -> ", trim(msg)
        end if
    end subroutine assert_true

    subroutine assert_eq_i4(actual, expected, test_name, msg)
        integer(kind=i4), intent(in) :: actual, expected
        character(len=*), intent(in) :: test_name, msg
        total_tests = total_tests + 1
        if (actual == expected) then
            passed_tests = passed_tests + 1
        else
            failed_tests = failed_tests + 1
            print *, "[FAIL] ", trim(test_name), " -> ", trim(msg), &
                     " | Expected: ", expected, " Actual: ", actual
        end if
    end subroutine assert_eq_i4

    subroutine assert_eq_sp(actual, expected, tol, test_name, msg)
        real(kind=dp), intent(in) :: actual, expected, tol
        character(len=*), intent(in) :: test_name, msg
        total_tests = total_tests + 1
        if (abs(actual - expected) <= tol) then
            passed_tests = passed_tests + 1
        else
            failed_tests = failed_tests + 1
            print *, "[FAIL] ", trim(test_name), " -> ", trim(msg), &
                     " | Expected: ", expected, " Actual: ", actual
        end if
    end subroutine assert_eq_sp

    subroutine assert_eq_c4(actual, expected, tol, test_name, msg)
        complex(kind=dp), intent(in) :: actual, expected
        real(kind=dp), intent(in) :: tol
        character(len=*), intent(in) :: test_name, msg
        total_tests = total_tests + 1
        if (abs(real(actual, sp) - real(expected, sp)) <= tol .and. &
            abs(aimag(actual) - aimag(expected)) <= tol) then
            passed_tests = passed_tests + 1
        else
            failed_tests = failed_tests + 1
            print *, "[FAIL] ", trim(test_name), " -> ", trim(msg), &
                     " | Expected: ", expected, " Actual: ", actual
        end if
    end subroutine assert_eq_c4

    ! Helper to ensure clean zero-initialized object state before construct
    subroutine init_clean_obj(obj)
        type(pm_bb_cmplx_sin_signal_c8_t), intent(inout) :: obj
        if (allocated(obj%m_signal_samples)) deallocate(obj%m_signal_samples)
        obj%m_nsamples = 0_i4
        obj%m_nK = 0_i4
        obj%m_w0 = 0.0_dp
        obj%m_ph = 0.0_dp
        obj%m_n = 0.0_dp
        obj%m_A = 0.0_dp
        obj%m_P = 0.0_dp
        obj%m_build_state = .false.
    end subroutine init_clean_obj

    !===========================================================================
    ! 1. FUNCTIONAL / NOMINAL EXECUTION TESTS
    !===========================================================================

    subroutine test_construct_nominal()
        character(len=*), parameter :: tname = "test_construct_nominal"
        type(pm_bb_cmplx_sin_signal_c8_t) :: sig
        integer(kind=i4) :: ier
        integer(kind=i4), parameter :: nsamples = 64_i4
        integer(kind=i4), parameter :: nK = 4_i4
        real(kind=dp), parameter :: w0 = 10.5_dp
        real(kind=dp), parameter :: ph = 0.25_dp
        real(kind=dp), parameter :: n  = 2.0_dp
        real(kind=dp), parameter :: A  = 1.5_dp
        real(kind=dp), parameter :: P  = 1.0_dp

        print *, "[RUN ] ", tname
        call init_clean_obj(sig)

        call construct(sig, nsamples, nK, w0, ph, n, A, P, ier)

        call assert_eq_i4(ier, 0_i4, tname, "ier should be 0 on nominal construct")
        call assert_true(logical(sig%m_build_state), tname, "m_build_state should be .true.")
        call assert_true(allocated(sig%m_signal_samples), tname, "m_signal_samples must be allocated")
        call assert_eq_i4(size(sig%m_signal_samples), nsamples, tname, "allocated size mismatch")
        call assert_eq_i4(sig%m_nsamples, nsamples, tname, "m_nsamples mismatch")
        call assert_eq_i4(sig%m_nK, nK, tname, "m_nK mismatch")
        call assert_eq_sp(sig%m_w0, w0, 1.0e-6_dp, tname, "m_w0 mismatch")
        call assert_eq_sp(sig%m_ph, ph, 1.0e-6_dp, tname, "m_ph mismatch")
        call assert_eq_sp(sig%m_n,  n,  1.0e-6_dp, tname, "m_n mismatch")
        call assert_eq_sp(sig%m_A,  A,  1.0e-6_dp, tname, "m_A mismatch")
        call assert_eq_sp(sig%m_P,  P,  1.0e-6_dp, tname, "m_P mismatch")

        call destroy(sig, .true._i4, ier)
        call assert_eq_i4(ier, 0_i4, tname, "cleanup destroy failed")
    end subroutine test_construct_nominal

    subroutine test_clear_samples_nominal()
        character(len=*), parameter :: tname = "test_clear_samples_nominal"
        type(pm_bb_cmplx_sin_signal_c8_t) :: sig
        integer(kind=i4) :: ier, i
        complex(kind=dp), parameter :: fill_val1 = (3.25_dp, -1.75_dp)
        complex(kind=dp), parameter :: fill_val2 = (-0.5_dp, 4.125_dp)

        print *, "[RUN ] ", tname
        call init_clean_obj(sig)
        ! Test with non-multiple-of-4 sample count (e.g., 19) to exercise unrolled loop + remainder loop
        call construct(sig, 19_i4, 3_i4, 5.0_dp, 0.0_dp, 1.0_dp, 2.0_dp, 1.0_dp, ier)
        call assert_eq_i4(ier, 0_i4, tname, "construct failed")

        ! Branch 1: use_memset = .true. (whole-array assignment)
        call clear_samples(sig, .true._i4, fill_val1, ier)
        call assert_eq_i4(ier, 0_i4, tname, "clear_samples (use_memset=.true.) ier should be 0")
        do i = 1, 19
            call assert_eq_c4(sig%m_signal_samples(i), fill_val1, 1.0e-6_dp, tname, "sample mismatch for use_memset=.true.")
        end do

        ! Branch 2: use_memset = .false. (4x unrolled manual loop + remainder loop)
        call clear_samples(sig, .false._i4, fill_val2, ier)
        call assert_eq_i4(ier, 0_i4, tname, "clear_samples (use_memset=.false.) ier should be 0")
        do i = 1, 19
            call assert_eq_c4(sig%m_signal_samples(i), fill_val2, 1.0e-6_dp, tname, "sample mismatch for use_memset=.false.")
        end do

        call destroy(sig, .true._i4, ier)
    end subroutine test_clear_samples_nominal

    subroutine test_copy_create_nominal()
        character(len=*), parameter :: tname = "test_copy_create_nominal"
        type(pm_bb_cmplx_sin_signal_c8_t) :: src, dst1, dst2
        integer(kind=i4) :: ier, i
        integer(kind=i4), parameter :: nsamp = 23_i4

        print *, "[RUN ] ", tname
        call init_clean_obj(src)
        call init_clean_obj(dst1)
        call init_clean_obj(dst2)

        call construct(src, nsamp, 4_i4, 12.0_dp, 0.5_dp, 3.0_dp, 2.5_dp, 1.5_dp, ier)
        do i = 1, nsamp
            src%m_signal_samples(i) = cmplx(real(i, sp), -real(i * 2, sp), kind=dp)
        end do

        ! Branch 1: use_memset = .true.
        call copy_create(dst1, src, .true._i4, ier)
        call assert_eq_i4(ier, 0_i4, tname, "copy_create (use_memset=.true.) ier should be 0")
        call assert_true(logical(dst1%m_build_state), tname, "dst1 m_build_state should be .true.")
        call assert_true(allocated(dst1%m_signal_samples), tname, "dst1 array should be allocated")
        call assert_eq_i4(dst1%m_nsamples, src%m_nsamples, tname, "dst1 m_nsamples mismatch")
        call assert_eq_i4(dst1%m_nK, src%m_nK, tname, "dst1 m_nK mismatch")
        call assert_eq_sp(dst1%m_w0, src%m_w0, 1.0e-6_dp, tname, "dst1 m_w0 mismatch")
        call assert_eq_sp(dst1%m_ph, src%m_ph, 1.0e-6_dp, tname, "dst1 m_ph mismatch")
        call assert_eq_sp(dst1%m_n,  src%m_n,  1.0e-6_dp, tname, "dst1 m_n mismatch")
        call assert_eq_sp(dst1%m_A,  src%m_A,  1.0e-6_dp, tname, "dst1 m_A mismatch")
        call assert_eq_sp(dst1%m_P,  src%m_P,  1.0e-6_dp, tname, "dst1 m_P mismatch")
        do i = 1, nsamp
            call assert_eq_c4(dst1%m_signal_samples(i), src%m_signal_samples(i), 1.0e-6_dp, tname, "dst1 sample mismatch")
        end do

        ! Branch 2: use_memset = .false.
        call copy_create(dst2, src, .false._i4, ier)
        call assert_eq_i4(ier, 0_i4, tname, "copy_create (use_memset=.false.) ier should be 0")
        call assert_true(logical(dst2%m_build_state), tname, "dst2 m_build_state should be .true.")
        do i = 1, nsamp
            call assert_eq_c4(dst2%m_signal_samples(i), src%m_signal_samples(i), 1.0e-6_dp, tname, "dst2 sample mismatch")
        end do

        ! Verify deep copy independence
        src%m_signal_samples(1) = (999.0_dp, 999.0_dp)
        call assert_eq_c4(dst1%m_signal_samples(1), (1.0_dp, -2.0_dp), 1.0e-6_dp, tname, "dst1 must be independent deep copy")
        call assert_eq_c4(dst2%m_signal_samples(1), (1.0_dp, -2.0_dp), 1.0e-6_dp, tname, "dst2 must be independent deep copy")

        call destroy(src, .true._i4, ier)
        call destroy(dst1, .true._i4, ier)
        call destroy(dst2, .true._i4, ier)
    end subroutine test_copy_create_nominal

    subroutine test_copy_assign_nominal()
        character(len=*), parameter :: tname = "test_copy_assign_nominal"
        type(pm_bb_cmplx_sin_signal_c8_t) :: src, dst
        integer(kind=i4) :: ier, i
        integer(kind=i4), parameter :: nsamp_src = 29_i4
        integer(kind=i4), parameter :: nsamp_dst = 12_i4

        print *, "[RUN ] ", tname
        call init_clean_obj(src)
        call init_clean_obj(dst)

        call construct(src, nsamp_src, 5_i4, 20.0_dp, 1.0_dp, 4.0_dp, 3.0_dp, 2.0_dp, ier)
        call construct(dst, nsamp_dst, 2_i4, 4.0_dp, 0.1_dp, 1.0_dp, 0.5_dp, 0.5_dp, ier)

        do i = 1, nsamp_src
            src%m_signal_samples(i) = cmplx(real(i, sp) * 0.5_dp, real(i, dp) * 0.25_dp, kind=dp)
        end do

        ! Branch 1: use_memset = .true.
        call copy_assign(dst, src, .true._i4, ier)
        call assert_eq_i4(ier, 0_i4, tname, "copy_assign (use_memset=.true.) ier should be 0")
        call assert_eq_i4(dst%m_nsamples, nsamp_src, tname, "dst m_nsamples resized mismatch")
        call assert_eq_i4(size(dst%m_signal_samples), nsamp_src, tname, "dst array size mismatch after assign")
        call assert_eq_i4(dst%m_nK, src%m_nK, tname, "dst m_nK mismatch")
        call assert_eq_sp(dst%m_w0, src%m_w0, 1.0e-6_dp, tname, "dst m_w0 mismatch")
        do i = 1, nsamp_src
            call assert_eq_c4(dst%m_signal_samples(i), src%m_signal_samples(i), 1.0e-6_dp, tname, "dst sample mismatch (.true.)")
        end do

        ! Modify src and test Branch 2: use_memset = .false.
        do i = 1, nsamp_src
            src%m_signal_samples(i) = cmplx(-real(i, sp), real(i, sp), kind=sp)
        end do
        call copy_assign(dst, src, .false._i4, ier)
        call assert_eq_i4(ier, 0_i4, tname, "copy_assign (use_memset=.false.) ier should be 0")
        do i = 1, nsamp_src
            call assert_eq_c4(dst%m_signal_samples(i), src%m_signal_samples(i), 1.0e-6_dp, tname, "dst sample mismatch (.false.)")
        end do

        call destroy(src, .true._i4, ier)
        call destroy(dst, .true._i4, ier)
    end subroutine test_copy_assign_nominal

    subroutine test_show_nominal()
        character(len=*), parameter :: tname = "test_show_nominal"
        type(pm_bb_cmplx_sin_signal_c8_t) :: sig
        integer(kind=i4) :: ier

        print *, "[RUN ] ", tname
        call init_clean_obj(sig)
        call construct(sig, 16_i4, 2_i4, 8.0_dp, 0.0_dp, 1.0_dp, 1.0_dp, 1.0_dp, ier)
        call clear_samples(sig, .true._i4, (0.0_dp, 0.0_dp), ier)

        call show(sig, ier)
        call assert_eq_i4(ier, 0_i4, tname, "show should succeed with ier = 0 on built object")

        call destroy(sig, .true._i4, ier)
    end subroutine test_show_nominal

    subroutine test_destroy_nominal()
        character(len=*), parameter :: tname = "test_destroy_nominal"
        type(pm_bb_cmplx_sin_signal_c8_t) :: sig1, sig2
        integer(kind=i4) :: ier

        print *, "[RUN ] ", tname
        call init_clean_obj(sig1)
        call init_clean_obj(sig2)

        ! Case 1: destroy with to_clear_values = .true.
        call construct(sig1, 16_i4, 3_i4, 5.0_dp, 0.5_dp, 2.0_dp, 1.5_dp, 1.0_dp, ier)
        call destroy(sig1, .true._i4, ier)
        call assert_eq_i4(ier, 0_i4, tname, "destroy(to_clear_values=.true.) ier should be 0")
        call assert_true(.not. logical(sig1%m_build_state), tname, "sig1 m_build_state must be .false.")
        call assert_true(.not. allocated(sig1%m_signal_samples), tname, "sig1 samples must be deallocated")
        call assert_eq_i4(sig1%m_nsamples, 0_i4, tname, "sig1 m_nsamples must be zeroed")
        call assert_eq_i4(sig1%m_nK, 0_i4, tname, "sig1 m_nK must be zeroed")
        call assert_eq_sp(sig1%m_w0, 0.0_dp, 1.0e-6_dp, tname, "sig1 m_w0 must be zeroed")
        call assert_eq_sp(sig1%m_ph, 0.0_dp, 1.0e-6_dp, tname, "sig1 m_ph must be zeroed")
        call assert_eq_sp(sig1%m_n,  0.0_dp, 1.0e-6_dp, tname, "sig1 m_n must be zeroed")
        call assert_eq_sp(sig1%m_A,  0.0_dp, 1.0e-6_dp, tname, "sig1 m_A must be zeroed")
        call assert_eq_sp(sig1%m_P,  0.0_dp, 1.0e-6_dp, tname, "sig1 m_P must be zeroed")

        ! Case 2: destroy with to_clear_values = .false.
        call construct(sig2, 16_i4, 3_i4, 5.0_dp, 0.5_dp, 2.0_dp, 1.5_dp, 1.0_dp, ier)
        call destroy(sig2, .false._i4, ier)
        call assert_eq_i4(ier, 0_i4, tname, "destroy(to_clear_values=.false.) ier should be 0")
        call assert_true(.not. logical(sig2%m_build_state), tname, "sig2 m_build_state must be .false.")
        call assert_true(.not. allocated(sig2%m_signal_samples), tname, "sig2 samples must be deallocated")
        call assert_eq_i4(sig2%m_nsamples, 16_i4, tname, "sig2 m_nsamples must remain preserved")
        call assert_eq_i4(sig2%m_nK, 3_i4, tname, "sig2 m_nK must remain preserved")
        call assert_eq_sp(sig2%m_w0, 5.0_dp, 1.0e-6_dp, tname, "sig2 m_w0 must remain preserved")
    end subroutine test_destroy_nominal

    !===========================================================================
    ! 2. INPUT CORRECTNESS & BOUNDARY TESTS
    !===========================================================================

    subroutine test_input_boundaries_and_values()
        character(len=*), parameter :: tname = "test_input_boundaries_and_values"
        type(pm_bb_cmplx_sin_signal_c8_t) :: sig
        integer(kind=i4) :: ier

        print *, "[RUN ] ", tname

        ! Boundary 1: Exact minimum valid values (nsamples = 8, nK = 2, w0 = 1.0001, A = -1e-5, ph = 0, n = 0, P = 0)
        call init_clean_obj(sig)
        call construct(sig, 8_i4, 2_i4, 1.0001_dp, 0.0_dp, 0.0_dp, -1.0e-5_dp, 0.0_dp, ier)
        call assert_eq_i4(ier, 0_i4, tname, "exact lower boundary parameters should succeed")
        call destroy(sig, .true._i4, ier)

        ! Boundary 2: Negative w0 with abs(w0) > 1.0 (e.g., w0 = -1.0001)
        call init_clean_obj(sig)
        call construct(sig, 8_i4, 2_i4, -1.0001_dp, -3.14_dp, -2.0_dp, 1.0_dp, -1.0_dp, ier)
        call assert_eq_i4(ier, 0_i4, tname, "negative w0 with abs(w0) > 1.0 should succeed")
        call destroy(sig, .true._i4, ier)

        ! Boundary 3: abs(w0) == 1.0 (must fail with ier = -2)
        call init_clean_obj(sig)
        call construct(sig, 8_i4, 2_i4, 1.0_dp, 0.0_dp, 1.0_dp, 1.0_dp, 1.0_dp, ier)
        call assert_eq_i4(ier, -2_i4, tname, "w0 == 1.0 must fail with ier = -2")

        call init_clean_obj(sig)
        call construct(sig, 8_i4, 2_i4, -1.0_dp, 0.0_dp, 1.0_dp, 1.0_dp, 1.0_dp, ier)
        call assert_eq_i4(ier, -2_i4, tname, "w0 == -1.0 must fail with ier = -2")

        call init_clean_obj(sig)
        call construct(sig, 8_i4, 2_i4, 0.0_dp, 0.0_dp, 1.0_dp, 1.0_dp, 1.0_dp, ier)
        call assert_eq_i4(ier, -2_i4, tname, "w0 == 0.0 must fail with ier = -2")

        ! Boundary 4: A == 0.0 (must fail with ier = -3)
        call init_clean_obj(sig)
        call construct(sig, 8_i4, 2_i4, 2.0_dp, 0.0_dp, 1.0_dp, 0.0_dp, 1.0_dp, ier)
        call assert_eq_i4(ier, -3_i4, tname, "A == 0.0 must fail with ier = -3")

        ! Boundary 5: nK <= 1 (nK = 1 and nK = -5 must fail with ier = -4)
        call init_clean_obj(sig)
        call construct(sig, 8_i4, 1_i4, 2.0_dp, 0.0_dp, 1.0_dp, 1.0_dp, 1.0_dp, ier)
        call assert_eq_i4(ier, -4_i4, tname, "nK == 1 must fail with ier = -4")

        call init_clean_obj(sig)
        call construct(sig, 8_i4, -5_i4, 2.0_dp, 0.0_dp, 1.0_dp, 1.0_dp, 1.0_dp, ier)
        call assert_eq_i4(ier, -4_i4, tname, "nK == -5 must fail with ier = -4")

        ! Boundary 6: nsamples < 8 (nsamples = 7, 0, -10 must fail with ier = -5)
        call init_clean_obj(sig)
        call construct(sig, 7_i4, 2_i4, 2.0_dp, 0.0_dp, 1.0_dp, 1.0_dp, 1.0_dp, ier)
        call assert_eq_i4(ier, -5_i4, tname, "nsamples == 7 must fail with ier = -5")

        call init_clean_obj(sig)
        call construct(sig, 0_i4, 2_i4, 2.0_dp, 0.0_dp, 1.0_dp, 1.0_dp, 1.0_dp, ier)
        call assert_eq_i4(ier, -5_i4, tname, "nsamples == 0 must fail with ier = -5")

        call init_clean_obj(sig)
        call construct(sig, -10_i4, 2_i4, 2.0_dp, 0.0_dp, 1.0_dp, 1.0_dp, 1.0_dp, ier)
        call assert_eq_i4(ier, -5_i4, tname, "nsamples == -10 must fail with ier = -5")

        ! Boundary 7: clear_samples with exact multiples of 4 vs non-multiples (8, 9, 10, 11)
        call init_clean_obj(sig)
        call construct(sig, 8_i4, 2_i4, 2.0_dp, 0.0_dp, 1.0_dp, 1.0_dp, 1.0_dp, ier)
        call clear_samples(sig, .false._i4, (1.0_dp, 2.0_dp), ier)
        call assert_eq_i4(ier, 0_i4, tname, "clear_samples unrolled exact multiple of 4 (8) failed")
        call assert_eq_c4(sig%m_signal_samples(8), (1.0_dp, 2.0_dp), 1.0e-6_dp, tname, "element 8 mismatch")
        call destroy(sig, .true._i4, ier)

        call init_clean_obj(sig)
        call construct(sig, 9_i4, 2_i4, 2.0_dp, 0.0_dp, 1.0_dp, 1.0_dp, 1.0_dp, ier)
        call clear_samples(sig, .false._i4, (3.0_dp, 4.0_dp), ier)
        call assert_eq_i4(ier, 0_i4, tname, "clear_samples unrolled 4k+1 (9) failed")
        call assert_eq_c4(sig%m_signal_samples(9), (3.0_dp, 4.0_dp), 1.0e-6_dp, tname, "element 9 mismatch")
        call destroy(sig, .true._i4, ier)
    end subroutine test_input_boundaries_and_values

    !===========================================================================
    ! 3. DESTRUCTION / NEGATIVE / STATE-CORRUPTION & ERROR-HANDLING TESTS
    !===========================================================================

    subroutine test_destruction_construct()
        character(len=*), parameter :: tname = "test_destruction_construct"
        type(pm_bb_cmplx_sin_signal_c8_t) :: sig
        integer(kind=i4) :: ier

        print *, "[RUN ] ", tname
        call init_clean_obj(sig)

        ! Build once validly
        call construct(sig, 16_i4, 2_i4, 5.0_dp, 0.0_dp, 1.0_dp, 1.0_dp, 1.0_dp, ier)
        call assert_eq_i4(ier, 0_i4, tname, "initial construct failed")

        ! Attempt double construct on already built object -> must return ier = -1
        call construct(sig, 32_i4, 4_i4, 10.0_dp, 0.0_dp, 2.0_dp, 2.0_dp, 2.0_dp, ier)
        call assert_eq_i4(ier, -1_i4, tname, "double construct must fail with ier = -1")
        call assert_eq_i4(sig%m_nsamples, 16_i4, tname, "original m_nsamples must remain intact after failed re-construct")

        call destroy(sig, .true._i4, ier)

        ! Validation priority check: if m_build_state is .true. AND w0 is invalid, ier = -1 must take precedence
        sig%m_build_state = .true._i4
        call construct(sig, 4_i4, 0_i4, 0.0_dp, 0.0_dp, 0.0_dp, 0.0_dp, 0.0_dp, ier)
        call assert_eq_i4(ier, -1_i4, tname, "m_build_state=.true. check must precede parameter checks")
        sig%m_build_state = .false._i4
    end subroutine test_destruction_construct

    subroutine test_destruction_destroy()
        character(len=*), parameter :: tname = "test_destruction_destroy"
        type(pm_bb_cmplx_sin_signal_c8_t) :: sig
        integer(kind=i4) :: ier

        print *, "[RUN ] ", tname
        call init_clean_obj(sig)

        ! Error -1: destroy on unbuilt object (m_build_state == .false.)
        call destroy(sig, .true._i4, ier)
        call assert_eq_i4(ier, -1_i4, tname, "destroy on unbuilt object must return ier = -1")

        ! Error -2: corrupted state where m_build_state == .true. but m_signal_samples is unallocated
        sig%m_build_state = .true._i4
        call destroy(sig, .true._i4, ier)
        call assert_eq_i4(ier, -2_i4, tname, "destroy with corrupted unallocated array must return ier = -2")
        sig%m_build_state = .false._i4

        ! Double destroy check: valid construct -> destroy (0) -> destroy (-1)
        call construct(sig, 16_i4, 2_i4, 5.0_dp, 0.0_dp, 1.0_dp, 1.0_dp, 1.0_dp, ier)
        call destroy(sig, .true._i4, ier)
        call assert_eq_i4(ier, 0_i4, tname, "first destroy should succeed")
        call destroy(sig, .true._i4, ier)
        call assert_eq_i4(ier, -1_i4, tname, "second destroy (double free) must fail with ier = -1")
    end subroutine test_destruction_destroy

    subroutine test_destruction_clear_samples()
        character(len=*), parameter :: tname = "test_destruction_clear_samples"
        type(pm_bb_cmplx_sin_signal_c8_t) :: sig
        integer(kind=i4) :: ier

        print *, "[RUN ] ", tname
        call init_clean_obj(sig)

        ! Error -1: unbuilt object
        call clear_samples(sig, .true._i4, (1.0_dp, 1.0_dp), ier)
        call assert_eq_i4(ier, -1_i4, tname, "clear_samples on unbuilt object must return ier = -1")

        ! Error -2: state corruption (m_build_state = .true., array unallocated)
        sig%m_build_state = .true._i4
        call clear_samples(sig, .false._i4, (1.0_dp, 1.0_dp), ier)
        call assert_eq_i4(ier, -2_i4, tname, "clear_samples on corrupted state must return ier = -2")
        sig%m_build_state = .false._i4
    end subroutine test_destruction_clear_samples

    subroutine test_destruction_copy_create()
        character(len=*), parameter :: tname = "test_destruction_copy_create"
        type(pm_bb_cmplx_sin_signal_c8_t) :: src, dst
        integer(kind=i4) :: ier

        print *, "[RUN ] ", tname
        call init_clean_obj(src)
        call init_clean_obj(dst)

        ! Error -1: self copy_create (LOC(this) == LOC(other))
        call copy_create(src, src, .true._i4, ier)
        call assert_eq_i4(ier, -1_i4, tname, "self copy_create must fail with ier = -1")

        ! Error -2: destination (this) is already built
        call construct(dst, 16_i4, 2_i4, 5.0_dp, 0.0_dp, 1.0_dp, 1.0_dp, 1.0_dp, ier)
        call copy_create(dst, src, .true._i4, ier)
        call assert_eq_i4(ier, -2_i4, tname, "copy_create into already built dst must fail with ier = -2")
        call destroy(dst, .true._i4, ier)

        ! Error -3: source (other) is not built
        call copy_create(dst, src, .true._i4, ier)
        call assert_eq_i4(ier, -3_i4, tname, "copy_create from unbuilt src must fail with ier = -3")

        ! Error -4: source (other) has corrupted state (m_build_state = .true. but unallocated array)
        src%m_build_state = .true._i4
        call copy_create(dst, src, .true._i4, ier)
        call assert_eq_i4(ier, -4_i4, tname, "copy_create from corrupted src must fail with ier = -4")
        src%m_build_state = .false._i4
    end subroutine test_destruction_copy_create

    subroutine test_destruction_copy_assign()
        character(len=*), parameter :: tname = "test_destruction_copy_assign"
        type(pm_bb_cmplx_sin_signal_c8_t) :: src, dst
        integer(kind=i4) :: ier

        print *, "[RUN ] ", tname
        call init_clean_obj(src)
        call init_clean_obj(dst)

        ! Error -1: self copy_assign (LOC(this) == LOC(other))
        call copy_assign(dst, dst, .true._i4, ier)
        call assert_eq_i4(ier, -1_i4, tname, "self copy_assign must fail with ier = -1")

        ! Error -2: dst (this) is not built
        call copy_assign(dst, src, .true._i4, ier)
        call assert_eq_i4(ier, -2_i4, tname, "copy_assign to unbuilt dst must fail with ier = -2")

        ! Error -3: dst (this) has corrupted state (m_build_state = .true., array unallocated)
        dst%m_build_state = .true._i4
        call copy_assign(dst, src, .true._i4, ier)
        call assert_eq_i4(ier, -3_i4, tname, "copy_assign to corrupted dst must fail with ier = -3")
        dst%m_build_state = .false._i4

        ! Build dst properly to test source errors (-4 and -5)
        call construct(dst, 16_i4, 2_i4, 5.0_dp, 0.0_dp, 1.0_dp, 1.0_dp, 1.0_dp, ier)

        ! Error -4: src (other) is not built
        call copy_assign(dst, src, .true._i4, ier)
        call assert_eq_i4(ier, -4_i4, tname, "copy_assign from unbuilt src must fail with ier = -4")

        ! Error -5: src (other) has corrupted state (m_build_state = .true., array unallocated)
        src%m_build_state = .true._i4
        call copy_assign(dst, src, .true._i4, ier)
        call assert_eq_i4(ier, -5_i4, tname, "copy_assign from corrupted src must fail with ier = -5")
        src%m_build_state = .false._i4

        call destroy(dst, .true._i4, ier)
    end subroutine test_destruction_copy_assign

    subroutine test_destruction_show()
        character(len=*), parameter :: tname = "test_destruction_show"
        type(pm_bb_cmplx_sin_signal_c8_t) :: sig
        integer(kind=i4) :: ier

        print *, "[RUN ] ", tname
        call init_clean_obj(sig)

        ! Error -1: show on unbuilt object
        call show(sig, ier)
        call assert_eq_i4(ier, -1_i4, tname, "show on unbuilt object must fail with ier = -1")
    end subroutine test_destruction_show

    subroutine test_lifecycle_stress_and_aliasing()
        character(len=*), parameter :: tname = "test_lifecycle_stress_and_aliasing"
        type(pm_bb_cmplx_sin_signal_c8_t) :: a, b, c
        integer(kind=i4) :: ier, iter, sz
        logical(kind=i4) :: use_mem

        print *, "[RUN ] ", tname
        call init_clean_obj(a)
        call init_clean_obj(b)
        call init_clean_obj(c)

        ! Repeated construct -> clear -> copy_create -> copy_assign -> destroy cycles
        do iter = 1, 25
            sz = 8_i4 + iter * 3_i4
            use_mem = merge(.true._i4, .false._i4, mod(iter, 2) == 0)

            call construct(a, sz, 3_i4, 4.5_dp + real(iter, dp), 0.1_dp, 2.0_dp, 1.2_dp, 1.0_dp, ier)
            call assert_eq_i4(ier, 0_i4, tname, "stress loop construct(a) failed")

            call clear_samples(a, use_mem, cmplx(real(iter, dp), -real(iter, dp), kind=dp), ier)
            call assert_eq_i4(ier, 0_i4, tname, "stress loop clear_samples(a) failed")

            call copy_create(b, a, use_mem, ier)
            call assert_eq_i4(ier, 0_i4, tname, "stress loop copy_create(b, a) failed")

            if (iter == 1) then
                call construct(c, 8_i4, 2_i4, 2.0_dp, 0.0_dp, 1.0_dp, 1.0_dp, 1.0_dp, ier)
            end if
            call copy_assign(c, b, use_mem, ier)
            call assert_eq_i4(ier, 0_i4, tname, "stress loop copy_assign(c, b) failed")
            call assert_eq_c4(c%m_signal_samples(sz), cmplx(real(iter, dp), -real(iter, dp), kind=dp), &
                              1.0e-6_dp, tname, "stress loop final element verification failed")

            ! Self-aliasing checks mid-lifecycle when objects are validly constructed
            call copy_create(a, a, use_mem, ier)
            call assert_eq_i4(ier, -1_i4, tname, "mid-lifecycle self copy_create must fail with -1")

            call copy_assign(a, a, use_mem, ier)
            call assert_eq_i4(ier, -1_i4, tname, "mid-lifecycle self copy_assign must fail with -1")

            call destroy(a, .true._i4, ier)
            call assert_eq_i4(ier, 0_i4, tname, "stress loop destroy(a) failed")

            call destroy(b, .false._i4, ier)
            call assert_eq_i4(ier, 0_i4, tname, "stress loop destroy(b) failed")
        end do

        call destroy(c, .true._i4, ier)
        call assert_eq_i4(ier, 0_i4, tname, "final destroy(c) failed")
    end subroutine test_lifecycle_stress_and_aliasing

end program test_mod_pm_bb_cmplx_sin_signal_c8
