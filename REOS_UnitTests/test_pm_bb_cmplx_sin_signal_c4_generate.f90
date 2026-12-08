!/*MIT License
!Copyright (c) 2026 Bernard Gingold
!Permission is hereby granted, free of charge, to any person obtaining a copy
!of this software and associated documentation files (the "Software"), to deal
!in the Software without restriction, including without limitation the rights
!to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
!copies of the Software, and to permit persons to whom the Software is
!furnished to do so, subject to the following conditions:
!The above copyright notice and this permission notice shall be included in all
!copies or substantial portions of the Software.
!THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
!IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
!FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
!AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
!LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
!OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
!SOFTWARE.
!*/

module mod_test_pm_bb_cmplx_sin_signal_c4

#if 0
    ICC and ifort commands
    icc -c -std=c99 GMS_intrinsics_wrappers.c
    ifort -o test_pm_bb_cmplx_sin_signal_c4_generate -fp-model fast=2 -ftz -O3 -ggdb  -march=skylake-avx512 \
     -fopenmp -qopenmp -fpp -falign-functions=32 -warn all -qopt-report=5  GMS_kinds.f90  GMS_intrinsics_wrappers.o GMS_rand_distributions.f90 GMS_pm_bb_cmplx_sin_signal_c4.f90 test_pm_bb_cmplx_sin_signal_c4_generate.f90
    -------------------------------------------------------------------------------------------------------------------------------------------------
    ifx -o test_pm_bb_cmplx_sin_signal_c4_generate -fp-model fast=2 -ftz -O3  -march=skylake-avx512 -mtune=skylake-avx512 -warn all -fopenmp -qopenmp -fpp -falign-functions=32 -qopt-report=3 \ 
     GMS_kinds.f90  GMS_intrinsics_wrappers.o GMS_rand_distributions.f90 GMS_pm_bb_cmplx_sin_signal_c4.f90 test_pm_bb_cmplx_sin_signal_c4_generate.f90

    For assembly only:
    ifort -S  test_pm_bb_cmplx_sin_signal_c4_generate -fp-model fast=2 -ftz -O3 -ggdb  -march=skylake-avx512 \
     -fopenmp -qopenmp -fpp -falign-functions=32 -qopt-report=5 GMS_kinds.f90  GMS_intrinsics_wrappers.o GMS_rand_distributions.f90 GMS_pm_bb_cmplx_sin_signal_c4.f90 test_pm_bb_cmplx_sin_signal_c4_generate.f90
#endif

    !===================================================================================85
    !---------------------------- DESCRIPTION ------------------------------------------85
    !
    ! Module name:  mod_test_pm_bb_cmplx_sin_signal_c4
    !
    ! Purpose:      Comprehensive functional test suite for:
    !                 1) generate_with_user_data
    !                 2) generate_with_user_data_simd
    !                 3) generate_with_user_data_noisy
    !               from module mod_pm_bb_cmplx_cos_signal_c4.
    !
    ! Notes:        - Compilable Fortran 90 / Fortran 2003+ test module.
    !               - Uses realistic RF/communications signal scenarios:
    !                 * Constant envelope verification (|s(t)| == 1 for K = 1)
    !                 * Unmodulated carrier verification (zero symbols -> pure tone)
    !                 * Multi-symbol QPSK/BPSK/PAM phase modulation & superposition
    !                 * Analytical reference comparison against direct formula
    !                 * Indexing-convention & SIMD-vs-scalar behavioral checks
    !                 * Stochastic/noisy generation across all supported distributions
    !                   (normal, exponential, Weibull, beta) + invalid distribution trap
    !                 * Defensive error-code handling (uninitialized, dimension mismatch,
    !                   unallocated symbol matrix)
    !===================================================================================85
    use mod_kinds, only : i1, i4, i8, sp
    use mod_pm_bb_cmplx_sin_signal_c4
    implicit none
    private

    public :: run_all_pm_bb_cmplx_sin_tests
    public :: test_generate_with_user_data
    public :: test_generate_with_user_data_simd
    public :: test_generate_with_user_data_noisy
    public :: test_error_handling_and_edge_cases

    real(kind=sp), parameter :: TWO_PI = 6.283185307179586476925286766559_sp
    real(kind=sp), parameter :: TOL_SP = 1.0e-4_sp

contains

    !---------------------------------------------------------------------------
    ! Master Test Runner
    !---------------------------------------------------------------------------
    subroutine run_all_pm_bb_cmplx_sin_tests(total_passed, total_failed)
        implicit none
        integer(kind=i4), intent(out) :: total_passed
        integer(kind=i4), intent(out) :: total_failed
        integer(kind=i4) :: p, f

        total_passed = 0_i4
        total_failed = 0_i4

        print *, "========================================================================"
        print *, " FUNCTIONAL TEST SUITE: mod_pm_bb_cmplx_sin_signal_c4"
        print *, "========================================================================"

        call test_generate_with_user_data(p, f)
        total_passed = total_passed + p
        total_failed = total_failed + f

        call test_generate_with_user_data_simd(p, f)
        total_passed = total_passed + p
        total_failed = total_failed + f

        call test_generate_with_user_data_noisy(p, f)
        total_passed = total_passed + p
        total_failed = total_failed + f

        call test_error_handling_and_edge_cases(p, f)
        total_passed = total_passed + p
        total_failed = total_failed + f

        print *, "========================================================================"
        print *, " SUMMARY: Passed = ", total_passed, " | Failed = ", total_failed
        print *, "========================================================================"
    end subroutine run_all_pm_bb_cmplx_sin_tests

    !---------------------------------------------------------------------------
    ! 1) Functional Tests for generate_with_user_data
    !---------------------------------------------------------------------------
    subroutine test_generate_with_user_data(passed, failed)
        implicit none
        integer(kind=i4), intent(out) :: passed
        integer(kind=i4), intent(out) :: failed

        type(pm_bb_cmplx_sin_signal_c4_t) :: sig
        real(kind=sp), allocatable :: user_symbols(:,:)
        complex(kind=sp) :: ref_sample, diff
        real(kind=sp) :: max_err, env_err, mag, t_i, k_j, arg, pm
        real(kind=sp) :: carrier_arg, cos_c, sin_c, ibb, qbb, irf, qrf
        real(kind=sp) :: T_val, invTc, invT
        integer(kind=i4), parameter :: NSAMPLES = 1024_i4
        integer(kind=i4), parameter :: NK_SINGLE = 1_i4
        integer(kind=i4), parameter :: NK_MULTI  = 8_i4
        real(kind=sp), parameter :: W0 = 16.0_sp
        real(kind=sp), parameter :: PH = 0.35_sp
        real(kind=sp), parameter :: N_HARM = 2.0_sp
        real(kind=sp), parameter :: MOD_IDX = 1.25_sp
        real(kind=sp), parameter :: PERIOD_SCALE = 1.0_sp
        integer(kind=i4) :: i, j, ier
        logical :: ok

        passed = 0_i4
        failed = 0_i4
        sig%m_build_state = .false.

        print *, "--- [1] Testing generate_with_user_data ---"

        ! Test 1A: Zero-symbol unmodulated carrier & constant unit envelope (K = 1)
        call construct(sig, NSAMPLES, NK_SINGLE, W0, PH, N_HARM, MOD_IDX, PERIOD_SCALE, ier)
        allocate(user_symbols(NK_SINGLE, NSAMPLES))
        user_symbols = 0.0_sp

        call generate_with_user_data(sig, user_symbols, NSAMPLES, NK_SINGLE, ier)

        T_val = real(NSAMPLES, kind=sp)
        invTc = 1.0_sp / T_val
        max_err = 0.0_sp
        env_err = 0.0_sp

        do i = 1_i4, NSAMPLES
            t_i = real(i, kind=sp)
            carrier_arg = PH + TWO_PI * W0 * t_i * invTc
            ! With pm = 0: Ibb = 1, Qbb = 0 -> Irf = cos(carrier_arg), Qrf = sin(carrier_arg)
            ! sample = cmplx(Irf, -Qrf) = exp(-j * carrier_arg)
            ref_sample = cmplx(cos(carrier_arg), -sin(carrier_arg), kind=sp)
            diff = sig%m_signal_samples(i) - ref_sample
            max_err = max(max_err, abs(diff))
            mag = abs(sig%m_signal_samples(i))
            env_err = max(env_err, abs(mag - 1.0_sp))
        end do

        ok = (ier == 0_i4) .and. (max_err < TOL_SP) .and. (env_err < TOL_SP)
        call report_test("1A: Unmodulated CW carrier & unit envelope (K=1, sym=0)", ok, max_err, passed, failed)

        ! Test 1B: Realistic BPSK/PAM symbol stream with constant envelope check (K = 1)
        do i = 1_i4, NSAMPLES
            if (mod((i - 1_i4) / 64_i4, 2_i4) == 0_i4) then
                user_symbols(1, i) = 1.0_sp
            else
                user_symbols(1, i) = -1.0_sp
            end if
        end do

        call generate_with_user_data(sig, user_symbols, NSAMPLES, NK_SINGLE, ier)

        env_err = 0.0_sp
        do i = 1_i4, NSAMPLES
            mag = abs(sig%m_signal_samples(i))
            env_err = max(env_err, abs(mag - 1.0_sp))
        end do

        ok = (ier == 0_i4) .and. (env_err < TOL_SP)
        call report_test("1B: Constant-envelope property under +/-1 BPSK modulation", ok, env_err, passed, failed)

        deallocate(user_symbols)
        call destroy(sig, .true., ier)

        ! Test 1C: Multi-channel (K = 8) Gray-like 4-PAM symbol superposition vs exact analytical reference
        call construct(sig, NSAMPLES, NK_MULTI, W0, PH, N_HARM, MOD_IDX, PERIOD_SCALE, ier)
        allocate(user_symbols(NK_MULTI, NSAMPLES))

        do i = 1_i4, NSAMPLES
            do j = 1_i4, NK_MULTI
                ! Deterministic pseudo-random 4-PAM symbols {-1.5, -0.5, +0.5, +1.5}
                user_symbols(j, i) = real(mod(7_i4 * i + 13_i4 * j, 4_i4), kind=sp) - 1.5_sp
            end do
        end do

        call generate_with_user_data(sig, user_symbols, NSAMPLES, NK_MULTI, ier)

        T_val = real(NSAMPLES, kind=sp)
        invTc = 1.0_sp / T_val
        invT  = PERIOD_SCALE / T_val
        max_err = 0.0_sp

        do i = 1_i4, NSAMPLES
            t_i = real(i, kind=sp)
            carrier_arg = PH + TWO_PI * W0 * t_i * invTc
            cos_c = cos(carrier_arg)
            sin_c = sin(carrier_arg)
            ref_sample = (0.0_sp, 0.0_sp)
            do j = 1_i4, NK_MULTI
                k_j = real(j, kind=sp)
                arg = t_i - k_j * T_val
                pm  = 0.5_sp * MOD_IDX * (1.0_sp - cos(N_HARM * TWO_PI * arg * invT)) * user_symbols(j, i)
                ibb = cos(pm)
                qbb = sin(pm)
                irf = ibb * cos_c - qbb * sin_c
                qrf = qbb * cos_c + ibb * sin_c
                ref_sample = ref_sample + cmplx(irf, -qrf, kind=sp)
            end do
            max_err = max(max_err, abs(sig%m_signal_samples(i) - ref_sample))
        end do

        ok = (ier == 0_i4) .and. (max_err < TOL_SP)
        call report_test("1C: Multi-symbol (K=8) 4-PAM superposition exact accuracy", ok, max_err, passed, failed)

        deallocate(user_symbols)
        call destroy(sig, .true., ier)
    end subroutine test_generate_with_user_data

    !---------------------------------------------------------------------------
    ! 2) Functional Tests for generate_with_user_data_simd
    !---------------------------------------------------------------------------
    subroutine test_generate_with_user_data_simd(passed, failed)
        implicit none
        integer(kind=i4), intent(out) :: passed
        integer(kind=i4), intent(out) :: failed

        type(pm_bb_cmplx_sin_signal_c4_t) :: sig_simd, sig_scalar
        real(kind=sp), allocatable :: user_symbols(:,:)
        complex(kind=sp) :: ref_sample
        real(kind=sp) :: max_err, env_err, max_diff_shifted, t_i, k_j, arg, pm
        real(kind=sp) :: carrier_arg, cos_c, sin_c, ibb, qbb, irf, qrf
        real(kind=sp) :: T_val, invTc, invT
        ! Non-power-of-two sample & channel counts to exercise SIMD remainder loops
        integer(kind=i4), parameter :: NSAMPLES = 1031_i4
        integer(kind=i4), parameter :: NK_SIMD  = 19_i4
        real(kind=sp), parameter :: W0 = 24.0_sp
        real(kind=sp), parameter :: PH = 0.75_sp
        real(kind=sp), parameter :: N_HARM = 3.0_sp
        real(kind=sp), parameter :: MOD_IDX = 0.95_sp
        real(kind=sp), parameter :: PERIOD_SCALE = 1.0_sp
        integer(kind=i4) :: ii, jj, ier
        logical :: ok

        passed = 0_i4
        failed = 0_i4
        sig_simd%m_build_state   = .false.
        sig_scalar%m_build_state = .false.

        print *, "--- [2] Testing generate_with_user_data_simd ---"

        call construct(sig_simd, NSAMPLES, NK_SIMD, W0, PH, N_HARM, MOD_IDX, PERIOD_SCALE, ier)
        allocate(user_symbols(NK_SIMD, NSAMPLES))

        do ii = 1_i4, NSAMPLES
            do jj = 1_i4, NK_SIMD
                user_symbols(jj, ii) = sin(0.03_sp * real(ii * jj, kind=sp))
            end do
        end do

        call generate_with_user_data_simd(sig_simd, user_symbols, NSAMPLES, NK_SIMD, ier)

        ! Test 2A: Analytical 0-based SIMD loop verification (including non-multiple-of-SIMD-width tail)
        T_val = real(NSAMPLES, kind=sp)
        invTc = 1.0_sp / T_val
        invT  = PERIOD_SCALE / T_val
        max_err = 0.0_sp

        do ii = 0_i4, NSAMPLES - 1_i4
            t_i = real(ii, kind=sp)
            carrier_arg = PH + TWO_PI * W0 * t_i * invTc
            cos_c = cos(carrier_arg)
            sin_c = sin(carrier_arg)
            ref_sample = (0.0_sp, 0.0_sp)
            do jj = 0_i4, NK_SIMD - 1_i4
                k_j = real(jj, kind=sp)
                arg = t_i - k_j * T_val
                pm  = 0.5_sp * MOD_IDX * (1.0_sp - cos(N_HARM * TWO_PI * arg * invT)) * user_symbols(jj + 1_i4, ii + 1_i4)
                ibb = cos(pm)
                qbb = sin(pm)
                irf = ibb * cos_c - qbb * sin_c
                qrf = qbb * cos_c + ibb * sin_c
                ref_sample = ref_sample + cmplx(irf, -qrf, kind=sp)
            end do
            max_err = max(max_err, abs(sig_simd%m_signal_samples(ii + 1_i4) - ref_sample))
        end do

        ok = (ier == 0_i4) .and. (max_err < TOL_SP)
        call report_test("2A: SIMD kernel exact accuracy with odd tail (N=1031, K=19)", ok, max_err, passed, failed)

        call destroy(sig_simd, .true., ier)
        deallocate(user_symbols)

        ! Test 2B: Constant-envelope & integer-period equivalence against scalar routine
        ! When P is an integer (e.g., P=1.0), cos(n*2*pi*(t - k*T)*P/T) is invariant to k*T,
        ! and with ph=0, sample i of scalar (t=1..N) matches sample i+1 of SIMD (t=0..N-1).
        call construct(sig_simd,   NSAMPLES, 1_i4, W0, 0.0_sp, N_HARM, MOD_IDX, 1.0_sp, ier)
        call construct(sig_scalar, NSAMPLES, 1_i4, W0, 0.0_sp, N_HARM, MOD_IDX, 1.0_sp, ier)
        allocate(user_symbols(1_i4, NSAMPLES))
        user_symbols = 1.0_sp

        call generate_with_user_data_simd(sig_simd, user_symbols, NSAMPLES, 1_i4, ier)
        call generate_with_user_data(sig_scalar, user_symbols, NSAMPLES, 1_i4, ier)

        env_err = 0.0_sp
        max_diff_shifted = 0.0_sp
        do ii = 1_i4, NSAMPLES - 1_i4
            env_err = max(env_err, abs(abs(sig_simd%m_signal_samples(ii)) - 1.0_sp))
            max_diff_shifted = max(max_diff_shifted, &
                abs(sig_simd%m_signal_samples(ii + 1_i4) - sig_scalar%m_signal_samples(ii)))
        end do
        env_err = max(env_err, abs(abs(sig_simd%m_signal_samples(NSAMPLES)) - 1.0_sp))

        ok = (env_err < TOL_SP) .and. (max_diff_shifted < TOL_SP)
        call report_test("2B: SIMD unit envelope & 1-sample phase-aligned scalar match", ok, max_diff_shifted, passed, failed)

        deallocate(user_symbols)
        call destroy(sig_simd, .true., ier)
        call destroy(sig_scalar, .true., ier)
    end subroutine test_generate_with_user_data_simd

    !---------------------------------------------------------------------------
    ! 3) Functional Tests for generate_with_user_data_noisy
    !---------------------------------------------------------------------------
    subroutine test_generate_with_user_data_noisy(passed, failed)
        implicit none
        integer(kind=i4), intent(out) :: passed
        integer(kind=i4), intent(out) :: failed

        type(pm_bb_cmplx_sin_signal_c4_t) :: sig_noisy, sig_clean
        type(cmplx_sin_signal_c4_pdf_params_t) :: pdf_params
        real(kind=sp), allocatable :: user_symbols(:,:)
        real(kind=sp) :: max_diff, env_err, mean_power
        integer(kind=i4), parameter :: NSAMPLES = 2048_i4
        integer(kind=i4), parameter :: NK = 1_i4
        real(kind=sp), parameter :: W0 = 32.0_sp
        real(kind=sp), parameter :: PH = 0.0_sp
        real(kind=sp), parameter :: N_HARM = 2.0_sp
        real(kind=sp), parameter :: MOD_IDX = 0.8_sp
        real(kind=sp), parameter :: PERIOD_SCALE = 1.0_sp
        integer(kind=i4) :: i, ier
        logical :: ok

        passed = 0_i4
        failed = 0_i4
        sig_noisy%m_build_state = .false.
        sig_clean%m_build_state = .false.

        print *, "--- [3] Testing generate_with_user_data_noisy ---"

        ! Populate realistic PDF parameters
        pdf_params%random_gamma_s_r      = 1.0_sp
        pdf_params%random_gamma_s_i      = 1.0_sp
        pdf_params%random_gamma_first    = .true.
        pdf_params%random_gamma1_s_r     = 1.0_sp
        pdf_params%random_gamma1_s_i     = 1.0_sp
        pdf_params%random_gamma1_first   = .true.
        pdf_params%random_gamma2_s_r     = 1.0_sp
        pdf_params%random_gamma2_s_i     = 1.0_sp
        pdf_params%random_gamma2_first   = .true.
        pdf_params%random_chisq_ndf      = 4_i4
        pdf_params%random_chisq_first    = .true.
        pdf_params%random_weibull_a_r    = 1.5_sp
        pdf_params%random_weibull_a_i    = 1.5_sp
        pdf_params%random_beta_aa_r      = 2.0_sp
        pdf_params%random_beta_aa_i      = 2.0_sp
        pdf_params%random_beta_bb_r      = 5.0_sp
        pdf_params%random_beta_bb_i      = 5.0_sp
        pdf_params%random_beta_first     = .true.
        pdf_params%random_poisson_mu_r   = 3.0_sp
        pdf_params%random_poisson_mu_i   = 3.0_sp
        pdf_params%random_poisson_first  = .true.
        pdf_params%random_von_Misses_k_r = 1.0_sp
        pdf_params%random_von_Misses_k_i = 1.0_sp
        pdf_params%random_von_Misses_first = .true.

        call construct(sig_clean, NSAMPLES, NK, W0, PH, N_HARM, MOD_IDX, PERIOD_SCALE, ier)
        call construct(sig_noisy, NSAMPLES, NK, W0, PH, N_HARM, MOD_IDX, PERIOD_SCALE, ier)
        allocate(user_symbols(NK, NSAMPLES))
        user_symbols = 1.0_sp

        call generate_with_user_data(sig_clean, user_symbols, NSAMPLES, NK, ier)

        ! Test 3A: random_normal_clamped phase noise
        ! Phase noise perturbs instantaneous phase, so signal differs from clean
        ! while strictly preserving constant unit envelope |s(t)| == 1.
        call generate_with_user_data_noisy(sig_noisy, pdf_params, user_symbols, NSAMPLES, NK, &
                                           "random_normal_clamped", ier)
        call evaluate_noisy_signal(sig_noisy%m_signal_samples, sig_clean%m_signal_samples, &
                                   NSAMPLES, max_diff, env_err, mean_power)
        ok = (ier == 0_i4) .and. (max_diff > 1.0e-5_sp) .and. (env_err < TOL_SP) .and. &
             (abs(mean_power - 1.0_sp) < TOL_SP)
        call report_test("3A: Noisy PM with 'random_normal_clamped' (unit envelope + perturbation)", &
                         ok, env_err, passed, failed)

        ! Test 3B: random_exponential_clamped phase noise
        call generate_with_user_data_noisy(sig_noisy, pdf_params, user_symbols, NSAMPLES, NK, &
                                           "random_exponential_clamped", ier)
        call evaluate_noisy_signal(sig_noisy%m_signal_samples, sig_clean%m_signal_samples, &
                                   NSAMPLES, max_diff, env_err, mean_power)
        ok = (ier == 0_i4) .and. (max_diff > 1.0e-5_sp) .and. (env_err < TOL_SP)
        call report_test("3B: Noisy PM with 'random_exponential_clamped'", ok, env_err, passed, failed)

        ! Test 3C: random_weibull_clamped phase noise
        call generate_with_user_data_noisy(sig_noisy, pdf_params, user_symbols, NSAMPLES, NK, &
                                           "random_weibull_clamped", ier)
        call evaluate_noisy_signal(sig_noisy%m_signal_samples, sig_clean%m_signal_samples, &
                                   NSAMPLES, max_diff, env_err, mean_power)
        ok = (ier == 0_i4) .and. (max_diff > 1.0e-5_sp) .and. (env_err < TOL_SP)
        call report_test("3C: Noisy PM with 'random_weibull_clamped'", ok, env_err, passed, failed)

        ! Test 3D: random_beta_clamped phase noise
        call generate_with_user_data_noisy(sig_noisy, pdf_params, user_symbols, NSAMPLES, NK, &
                                           "random_beta_clamped", ier)
        call evaluate_noisy_signal(sig_noisy%m_signal_samples, sig_clean%m_signal_samples, &
                                   NSAMPLES, max_diff, env_err, mean_power)
        ok = (ier == 0_i4) .and. (max_diff > 1.0e-5_sp) .and. (env_err < TOL_SP)
        call report_test("3D: Noisy PM with 'random_beta_clamped'", ok, env_err, passed, failed)

        ! Test 3E: Unsupported distribution string must return ier = -4
        call generate_with_user_data_noisy(sig_noisy, pdf_params, user_symbols, NSAMPLES, NK, &
                                           "invalid_distribution_name", ier)
        ok = (ier == -4_i4)
        call report_test("3E: Invalid distribution name returns ier = -4", ok, real(ier, kind=sp), passed, failed)

        deallocate(user_symbols)
        call destroy(sig_clean, .true., ier)
        call destroy(sig_noisy, .true., ier)
    end subroutine test_generate_with_user_data_noisy

    !---------------------------------------------------------------------------
    ! 4) Defensive Error Handling & Edge-Case Tests across all 3 Subroutines
    !---------------------------------------------------------------------------
    subroutine test_error_handling_and_edge_cases(passed, failed)
        implicit none
        integer(kind=i4), intent(out) :: passed
        integer(kind=i4), intent(out) :: failed

        type(pm_bb_cmplx_sin_signal_c4_t) :: sig
        type(cmplx_sin_signal_c4_pdf_params_t) :: pdf_params
        real(kind=sp), allocatable :: user_symbols(:,:)
        integer(kind=i4) :: ier1, ier2, ier3
        logical :: ok

        passed = 0_i4
        failed = 0_i4
        sig%m_build_state = .false.

        print *, "--- [4] Testing Error Handling & Edge Cases ---"

        ! Test 4A: Calling generation routines on an unbuilt object -> ier = -1
        allocate(user_symbols(2_i4, 16_i4))
        user_symbols = 1.0_sp

        call generate_with_user_data(sig, user_symbols, 16_i4, 2_i4, ier1)
        call generate_with_user_data_simd(sig, user_symbols, 16_i4, 2_i4, ier2)
        call generate_with_user_data_noisy(sig, pdf_params, user_symbols, 16_i4, 2_i4, &
                                           "random_normal_clamped", ier3)

        ok = (ier1 == -1_i4) .and. (ier2 == -1_i4) .and. (ier3 == -1_i4)
        call report_test("4A: Unbuilt object returns ier = -1 across all 3 routines", &
                         ok, real(ier1, kind=sp), passed, failed)

        ! Build valid object (nsamples=16, nK=2)
        call construct(sig, 16_i4, 2_i4, 4.0_sp, 0.0_sp, 1.0_sp, 1.0_sp, 1.0_sp, ier1)

        ! Test 4B: Dimension mismatch (n_T /= m_nsamples) -> ier = -2 (scalar/noisy), ier = -3 (simd)
        call generate_with_user_data(sig, user_symbols, 32_i4, 2_i4, ier1)
        call generate_with_user_data_noisy(sig, pdf_params, user_symbols, 32_i4, 2_i4, &
                                           "random_normal_clamped", ier2)
        call generate_with_user_data_simd(sig, user_symbols, 32_i4, 2_i4, ier3)

        ok = (ier1 == -2_i4) .and. (ier2 == -2_i4) .and. (ier3 == -3_i4)
        call report_test("4B: Dimension mismatch returns expected negative error codes", &
                         ok, real(ier3, kind=sp), passed, failed)

        ! Test 4C: Unallocated user_symbols array -> ier = -3 (scalar/noisy)
        deallocate(user_symbols)
        call generate_with_user_data(sig, user_symbols, 16_i4, 2_i4, ier1)
        call generate_with_user_data_noisy(sig, pdf_params, user_symbols, 16_i4, 2_i4, &
                                           "random_normal_clamped", ier2)

        ok = (ier1 == -3_i4) .and. (ier2 == -3_i4)
        call report_test("4C: Unallocated user_symbols returns ier = -3", &
                         ok, real(ier1, kind=sp), passed, failed)

        ! Test 4D: Undersized allocated user_symbols in SIMD routine -> ier = -5
        allocate(user_symbols(1_i4, 8_i4))
        user_symbols = 1.0_sp
        call generate_with_user_data_simd(sig, user_symbols, 16_i4, 2_i4, ier3)
        ok = (ier3 == -5_i4)
        call report_test("4D: Undersized user_symbols in SIMD routine returns ier = -5", &
                         ok, real(ier3, kind=sp), passed, failed)

        deallocate(user_symbols)
        call destroy(sig, .true., ier1)
    end subroutine test_error_handling_and_edge_cases

    !---------------------------------------------------------------------------
    ! Internal Helper: Evaluate Noisy vs Clean Signal Statistics
    !---------------------------------------------------------------------------
    subroutine evaluate_noisy_signal(noisy_sig, clean_sig, nsamples, max_diff, env_err, mean_power)
        implicit none
        complex(kind=sp), intent(in)  :: noisy_sig(:)
        complex(kind=sp), intent(in)  :: clean_sig(:)
        integer(kind=i4), intent(in)  :: nsamples
        real(kind=sp),    intent(out) :: max_diff
        real(kind=sp),    intent(out) :: env_err
        real(kind=sp),    intent(out) :: mean_power

        integer(kind=i4) :: i
        real(kind=sp) :: mag, pwr_sum

        max_diff = 0.0_sp
        env_err  = 0.0_sp
        pwr_sum  = 0.0_sp

        do i = 1_i4, nsamples
            max_diff = max(max_diff, abs(noisy_sig(i) - clean_sig(i)))
            mag      = abs(noisy_sig(i))
            env_err  = max(env_err, abs(mag - 1.0_sp))
            pwr_sum  = pwr_sum + mag * mag
        end do

        mean_power = pwr_sum / real(nsamples, kind=sp)
    end subroutine evaluate_noisy_signal

    !---------------------------------------------------------------------------
    ! Internal Helper: Formatted Test Assertion Logger
    !---------------------------------------------------------------------------
    subroutine report_test(test_name, cond, metric, passed, failed)
        implicit none
        character(len=*), intent(in)    :: test_name
        logical,          intent(in)    :: cond
        real(kind=sp),    intent(in)    :: metric
        integer(kind=i4), intent(inout) :: passed
        integer(kind=i4), intent(inout) :: failed

        if (cond) then
            passed = passed + 1_i4
            print '(A, A, A, ES12.4)', "  [PASS] ", test_name, " | metric = ", metric
        else
            failed = failed + 1_i4
            print '(A, A, A, ES12.4)', "  [FAIL] ", test_name, " | metric = ", metric
        end if
    end subroutine report_test

end module mod_test_pm_bb_cmplx_sin_signal_c4

!===================================================================================85
!---------------------------- DESCRIPTION ------------------------------------------85
!
!          Program name: main
!
!          Purpose:
!                       Driver program to execute the functional test suite for
!                       mod_pm_bb_cmplx_cos_signal_c4.
!
!          Author:
!                       Generated Test Driver
!
!===================================================================================85

program main
    use mod_kinds, only : i4
    use mod_test_pm_bb_cmplx_sin_signal_c4, only : run_all_pm_bb_cmplx_sin_tests
    implicit none

    integer(kind=i4) :: num_passed
    integer(kind=i4) :: num_failed

    num_passed = 0_i4
    num_failed = 0_i4

    print '(A)', "====================================================================="
    print '(A)', "  Starting Functional Test Suite: mod_pm_bb_cmplx_cos_signal_c4"
    print '(A)', "====================================================================="

    call run_all_pm_bb_cmplx_sin_tests(num_passed, num_failed)

    print '(A)', "====================================================================="
    print '(A,I0)', "  Tests Passed : ", num_passed
    print '(A,I0)', "  Tests Failed : ", num_failed
    print '(A)', "====================================================================="

    if (num_failed > 0_i4) then
        error stop 1
    end if

end program main
