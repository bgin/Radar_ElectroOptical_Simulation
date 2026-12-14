!===================================================================================85
!---------------------------- DESCRIPTION ------------------------------------------85
!
!          Module  name: test_mod_pm_bb_cmplx_sinc_signal_c4
!
!          Purpose:
!                       Comprehensive functional test suite for:
!                         1) generate_with_user_data
!                         2) generate_with_user_data_simd
!                         3) generate_with_user_data_noisy
!                       from module mod_pm_bb_cmplx_sinc_signal_c4.
!
!          Notes:
!                       - Compilable Fortran 90 / Fortran 2003+ test module.
!                       - Uses realistic RF/communications signal scenarios:
!                         * Constant envelope verification (|s(t)| == 1 for K = 1)
!                         * Unmodulated carrier verification (zero symbols -> pure tone)
!                         * Multi-symbol BPSK/PAM/QPSK-like phase modulation & superposition
!                         * Analytical reference comparison against direct formula
!                         * Indexing-convention & SIMD-vs-scalar behavioral checks
!                         * Stochastic/noisy generation across all supported distributions
!                           (normal, exponential, Weibull, beta) + invalid distribution trap
!                         * Defensive error-code handling (uninitialized, dimension mismatch,
!                           unallocated symbol matrix)
!
!===================================================================================85

#if 0
    ICC and ifort commands
    icc -c -std=c99 GMS_intrinsics_wrappers.c
    ifort -o test_pm_bb_cmplx_sinc_signal_c4_generate -fp-model fast=2 -ftz -O3 -ggdb  -march=skylake-avx512 \
     -fopenmp -qopenmp -fpp -falign-functions=32 -warn all -qopt-report=5  GMS_kinds.f90  GMS_intrinsics_wrappers.o GMS_rand_distributions.f90 GMS_pm_bb_cmplx_sinc_signal_c4.f90 test_pm_bb_cmplx_sinc_signal_c4_generate.f90
    -------------------------------------------------------------------------------------------------------------------------------------------------
    ifx -o test_pm_bb_cmplx_sinc_signal_c4_generate -fp-model fast=2 -ftz -O3  -march=skylake-avx512 -mtune=skylake-avx512 -warn all -fopenmp -qopenmp -fpp -falign-functions=32 -qopt-report=3 \ 
     GMS_kinds.f90  GMS_intrinsics_wrappers.o GMS_rand_distributions.f90 GMS_pm_bb_cmplx_sinc_signal_c4.f90 test_pm_bb_cmplx_sinc_signal_c4_generate.f90

    For assembly only:
    ifort -S  test_pm_bb_cmplx_sin_signal_c4_generate -fp-model fast=2 -ftz -O3 -ggdb  -march=skylake-avx512 \
     -fopenmp -qopenmp -fpp -falign-functions=32 -qopt-report=5 GMS_kinds.f90  GMS_intrinsics_wrappers.o GMS_rand_distributions.f90 GMS_pm_bb_cmplx_sinc_signal_c4.f90 test_pm_bb_cmplx_sinc_signal_c4_generate.f90
#endif

module test_mod_pm_bb_cmplx_sinc_signal_c4
    use, intrinsic :: ieee_arithmetic, only : ieee_is_nan, ieee_is_finite
    use mod_kinds, only : i1, i4, i8, sp
    use mod_pm_bb_cmplx_sinc_signal_c4
    implicit none
    private

    public :: run_all_tests

    ! Mirror module-private error codes from mod_pm_bb_cmplx_sinc_signal_c4
    integer(kind=i4), parameter :: ERR_NONE                =  0_i4
    integer(kind=i4), parameter :: ERR_ALREADY_BUILT       = -1_i4
    integer(kind=i4), parameter :: ERR_INVALID_W0          = -2_i4
    integer(kind=i4), parameter :: ERR_ZERO_AMP            = -3_i4
    integer(kind=i4), parameter :: ERR_INVALID_NK          = -4_i4
    integer(kind=i4), parameter :: ERR_LOW_SAMPLES         = -5_i4
    integer(kind=i4), parameter :: ERR_INVALID_P           = -6_i4
    integer(kind=i4), parameter :: ERR_INVALID_N           = -7_i4
    integer(kind=i4), parameter :: ERR_ALLOC_FAIL          = -8_i4
    integer(kind=i4), parameter :: ERR_NOT_ALLOCATED       = -9_i4
    integer(kind=i4), parameter :: ERR_UNBUILT             = -10_i4
    integer(kind=i4), parameter :: ERR_SELF_ASSIGNMENT     = -11_i4
    integer(kind=i4), parameter :: ERR_PERIOD_T_MISMATCH   = -12_i4
    integer(kind=i4), parameter :: ERR_PERIOD_K_MISMATCH   = -13_i4
    integer(kind=i4), parameter :: ERR_INVALID_RV_ARG      = -14_i4
    integer(kind=i4), parameter :: ERR_INVALID_T           = -15_i4
    integer(kind=i4), parameter :: ERR_INVALID_K           = -16_i4
    integer(kind=i4), parameter :: ERR_USYM_DIM1_MISMATCH  = -17_i4
    integer(kind=i4), parameter :: ERR_USYM_DIM2_MISMATCH  = -18_i4

    real(kind=sp), parameter :: PI_SP     = 3.14159265358979323846264338328_sp
    real(kind=sp), parameter :: TWO_PI_SP = 6.283185307179586476925286766559_sp
    real(kind=sp), parameter :: TOL_SP    = 1.0e-5_sp

contains

    subroutine assert_true(cond, test_name, detail, passed, total)
        logical,          intent(in)    :: cond
        character(len=*), intent(in)    :: test_name
        character(len=*), intent(in)    :: detail
        integer(kind=i4), intent(inout) :: passed, total

        total = total + 1_i4
        if (cond) then
            passed = passed + 1_i4
            print '(A, A)', "  [PASS] ", trim(test_name)
        else
            print '(A, A, A, A)', "  [FAIL] ", trim(test_name), " -> ", trim(detail)
        end if
    end subroutine assert_true

    pure complex(kind=sp) function ref_sinc_pm_sample(A, n_cyc, t_val, k_val, T_val, invT, invTc, w0, ph0, sym) result(s)
        real(kind=sp), intent(in) :: A, n_cyc, t_val, k_val, T_val, invT, invTc, w0, ph0, sym
        real(kind=sp) :: arg, sin_arg, sinc_val, pm, Ibb, Qbb, carrier_arg, c_car, s_car, Irf, Qrf

        arg     = t_val - k_val * T_val
        sin_arg = n_cyc * PI_SP * arg * invT
        if (abs(sin_arg) < 1.0e-6_sp) then
            sinc_val = 1.0_sp - (sin_arg * sin_arg) / 6.0_sp
        else
            sinc_val = sin(sin_arg) / sin_arg
        end if
        pm          = A * sinc_val * sym
        Ibb         = cos(pm)
        Qbb         = sin(pm)
        carrier_arg = ph0 + TWO_PI_SP * w0 * t_val * invTc
        c_car       = cos(carrier_arg)
        s_car       = sin(carrier_arg)
        Irf         = Ibb * c_car - Qbb * s_car
        Qrf         = Qbb * c_car + Ibb * s_car
        s           = cmplx(Irf, -Qrf, kind=sp)
    end function ref_sinc_pm_sample

    !---------------------------------------------------------------------------
    ! 1. Constant Envelope Verification (|s(t)| == 1 for K = 1)
    !---------------------------------------------------------------------------
    subroutine test_constant_envelope(passed, total)
        integer(kind=i4), intent(inout) :: passed, total
        type(pm_bb_cmplx_sinc_signal_c4_t) :: sig
        real(kind=sp), allocatable :: user_symbols(:,:)
        integer(kind=i4), parameter :: N_SAMP = 64_i4
        integer(kind=i4), parameter :: N_K    = 1_i4
        integer(kind=i4) :: ier, i
        real(kind=sp) :: max_dev, mag
        logical :: ok

        call construct(sig, N_SAMP, N_K, 4.0_sp, 0.35_sp, 2.0_sp, 1.25_sp, 1.0_sp, ier)
        allocate(user_symbols(N_K, N_SAMP))
        do i = 1, N_SAMP
            user_symbols(1, i) = cos(0.2_sp * real(i, kind=sp))
        end do

        call generate_with_user_data(sig, user_symbols, N_SAMP, N_K, ier)
        max_dev = 0.0_sp
        do i = 1, N_SAMP
            mag = abs(sig%m_signal_samples(i))
            max_dev = max(max_dev, abs(mag - 1.0_sp))
        end do
        ok = (ier == ERR_NONE) .and. (max_dev < TOL_SP)
        call assert_true(ok, "Scalar: Constant envelope |s(t)| == 1 for K=1", &
                         "Amplitude deviation exceeded single-precision tolerance", passed, total)

        call generate_with_user_data_simd(sig, user_symbols, N_SAMP, N_K, ier)
        max_dev = 0.0_sp
        do i = 1, N_SAMP
            mag = abs(sig%m_signal_samples(i))
            max_dev = max(max_dev, abs(mag - 1.0_sp))
        end do
        ok = (ier == ERR_NONE) .and. (max_dev < TOL_SP)
        call assert_true(ok, "SIMD: Constant envelope |s(t)| == 1 for K=1", &
                         "Amplitude deviation exceeded single-precision tolerance", passed, total)

        call destroy(sig, .true._i4, ier)
        deallocate(user_symbols)
    end subroutine test_constant_envelope

    !---------------------------------------------------------------------------
    ! 2. Unmodulated Carrier Verification (zero symbols -> pure tone)
    !---------------------------------------------------------------------------
    subroutine test_unmodulated_carrier(passed, total)
        integer(kind=i4), intent(inout) :: passed, total
        type(pm_bb_cmplx_sinc_signal_c4_t) :: sig
        real(kind=sp), allocatable :: user_symbols(:,:)
        integer(kind=i4), parameter :: N_SAMP = 32_i4
        integer(kind=i4), parameter :: N_K    = 3_i4
        real(kind=sp), parameter :: W0 = 3.0_sp, PH0 = 0.5_sp
        integer(kind=i4) :: ier, i
        real(kind=sp) :: t_i, theta, max_err_sc, max_err_sd
        complex(kind=sp) :: expected_sc, expected_sd
        logical :: ok

        call construct(sig, N_SAMP, N_K, W0, PH0, 1.5_sp, 2.0_sp, 1.0_sp, ier)
        allocate(user_symbols(N_K, N_SAMP))
        user_symbols = 0.0_sp

        ! Scalar path uses 1-based time index t_i = real(i)
        call generate_with_user_data(sig, user_symbols, N_SAMP, N_K, ier)
        max_err_sc = 0.0_sp
        do i = 1, N_SAMP
            t_i = real(i, kind=sp)
            theta = PH0 + TWO_PI_SP * W0 * t_i / real(N_SAMP, kind=sp)
            expected_sc = real(N_K, kind=sp) * cmplx(cos(theta), -sin(theta), kind=sp)
            max_err_sc = max(max_err_sc, abs(sig%m_signal_samples(i) - expected_sc))
        end do
        ok = (ier == ERR_NONE) .and. (max_err_sc < TOL_SP)
        call assert_true(ok, "Scalar: Zero symbols produce exact unmodulated carrier tone", &
                         "Scalar carrier mismatch against K*exp(-j*(ph0 + 2*pi*w0*t/T))", passed, total)

        ! SIMD path uses 0-based time index t_i = real(i - 1)
        call generate_with_user_data_simd(sig, user_symbols, N_SAMP, N_K, ier)
        max_err_sd = 0.0_sp
        do i = 1, N_SAMP
            t_i = real(i - 1_i4, kind=sp)
            theta = PH0 + TWO_PI_SP * W0 * t_i / real(N_SAMP, kind=sp)
            expected_sd = real(N_K, kind=sp) * cmplx(cos(theta), -sin(theta), kind=sp)
            max_err_sd = max(max_err_sd, abs(sig%m_signal_samples(i) - expected_sd))
        end do
        ok = (ier == ERR_NONE) .and. (max_err_sd < TOL_SP)
        call assert_true(ok, "SIMD: Zero symbols produce exact unmodulated carrier tone", &
                         "SIMD carrier mismatch against K*exp(-j*(ph0 + 2*pi*w0*t/T))", passed, total)

        call destroy(sig, .true._i4, ier)
        deallocate(user_symbols)
    end subroutine test_unmodulated_carrier

    !---------------------------------------------------------------------------
    ! 3. Multi-Symbol BPSK/PAM/QPSK-Phase Modulation & Superposition
    !---------------------------------------------------------------------------
    subroutine test_multi_symbol_modulation(passed, total)
        integer(kind=i4), intent(inout) :: passed, total
        type(pm_bb_cmplx_sinc_signal_c4_t) :: sig_multi, sig_single
        real(kind=sp), allocatable :: sym_multi(:,:), sym_single(:,:)
        complex(kind=sp), allocatable :: accum(:)
        integer(kind=i4), parameter :: N_SAMP = 48_i4
        integer(kind=i4), parameter :: N_K    = 4_i4
        real(kind=sp), parameter :: W0 = 2.5_sp, PH0 = -0.25_sp, N_CYC = 1.0_sp, AMP = 0.8_sp, PER = 1.0_sp
        real(kind=sp), parameter :: QPSK_PHASES(4) = [ -0.75_sp*PI_SP, -0.25_sp*PI_SP, 0.25_sp*PI_SP, 0.75_sp*PI_SP ]
        integer(kind=i4) :: ier, i, j
        real(kind=sp) :: max_diff, max_bound_err
        logical :: ok

        call construct(sig_multi, N_SAMP, N_K, W0, PH0, N_CYC, AMP, PER, ier)
        allocate(sym_multi(N_K, N_SAMP), accum(N_SAMP))

        ! Populate realistic BPSK (+/-1), 4-PAM (+/-1, +/-3), and QPSK phase levels
        do i = 1, N_SAMP
            sym_multi(1, i) = merge(1.0_sp, -1.0_sp, mod(i, 2) == 0)                 ! BPSK
            sym_multi(2, i) = real(2 * mod(i, 4) - 3, kind=sp)                       ! 4-PAM
            sym_multi(3, i) = QPSK_PHASES(mod(i, 4) + 1)                             ! QPSK phase constellation
            sym_multi(4, i) = QPSK_PHASES(mod(i + 2, 4) + 1)                         ! Shifted QPSK phase
        end do

        call generate_with_user_data(sig_multi, sym_multi, N_SAMP, N_K, ier)

        ! Verify envelope bound |s(t)| <= N_K for multi-component superposition
        max_bound_err = 0.0_sp
        do i = 1, N_SAMP
            if (abs(sig_multi%m_signal_samples(i)) > real(N_K, kind=sp) + TOL_SP) then
                max_bound_err = max(max_bound_err, abs(sig_multi%m_signal_samples(i)) - real(N_K, kind=sp))
            end if
        end do
        ok = (ier == ERR_NONE) .and. (max_bound_err == 0.0_sp)
        call assert_true(ok, "Multi-symbol superposition obeys |s(t)| <= N_K triangle bound", &
                         "Superposed envelope exceeded N_K", passed, total)

        ! Verify linear superposition across sub-components k = 1..N_K
        accum = (0.0_sp, 0.0_sp)
        allocate(sym_single(N_K, N_SAMP))
        do j = 1, N_K
            ! Compare against direct component-by-component formula
            do i = 1, N_SAMP
                accum(i) = accum(i) + ref_sinc_pm_sample(AMP, N_CYC, real(i, kind=sp), real(j, kind=sp), &
                                                         real(N_SAMP, kind=sp), PER/real(N_SAMP, kind=sp), &
                                                         1.0_sp/real(N_SAMP, kind=sp), W0, PH0, sym_multi(j, i))
            end do
        end do
        max_diff = maxval(abs(sig_multi%m_signal_samples - accum))
        ok = (max_diff < TOL_SP)
        call assert_true(ok, "Multi-symbol BPSK/PAM/QPSK superposition matches component sum", &
                         "Superposition mismatch across K wave components", passed, total)

        call destroy(sig_multi, .true._i4, ier)
        deallocate(sym_multi, sym_single, accum)
    end subroutine test_multi_symbol_modulation

    !---------------------------------------------------------------------------
    ! 4. Analytical Reference Comparison Against Direct Formula
    !---------------------------------------------------------------------------
    subroutine test_analytical_reference(passed, total)
        integer(kind=i4), intent(inout) :: passed, total
        type(pm_bb_cmplx_sinc_signal_c4_t) :: sig
        real(kind=sp), allocatable :: user_symbols(:,:)
        integer(kind=i4), parameter :: N_SAMP = 24_i4
        integer(kind=i4), parameter :: N_K    = 2_i4
        real(kind=sp), parameter :: W0 = 3.25_sp, PH0 = 0.7_sp, N_CYC = 1.75_sp, AMP = 1.4_sp, PER = 0.85_sp
        integer(kind=i4) :: ier, i, j
        real(kind=sp) :: T_val, invT, invTc, max_err
        complex(kind=sp) :: ref_val
        logical :: ok

        call construct(sig, N_SAMP, N_K, W0, PH0, N_CYC, AMP, PER, ier)
        allocate(user_symbols(N_K, N_SAMP))
        do i = 1, N_SAMP
            do j = 1, N_K
                user_symbols(j, i) = 0.5_sp * real(j, kind=sp) * sin(0.3_sp * real(i, kind=sp))
            end do
        end do

        call generate_with_user_data(sig, user_symbols, N_SAMP, N_K, ier)
        T_val = real(N_SAMP, kind=sp)
        invTc = 1.0_sp / T_val
        invT  = PER / T_val
        max_err = 0.0_sp

        do i = 1, N_SAMP
            ref_val = (0.0_sp, 0.0_sp)
            do j = 1, N_K
                ref_val = ref_val + ref_sinc_pm_sample(AMP, N_CYC, real(i, kind=sp), real(j, kind=sp), &
                                                       T_val, invT, invTc, W0, PH0, user_symbols(j, i))
            end do
            max_err = max(max_err, abs(sig%m_signal_samples(i) - ref_val))
        end do

        ok = (ier == ERR_NONE) .and. (max_err < TOL_SP)
        call assert_true(ok, "Analytical formula matches generate_with_user_data output", &
                         "Analytical reference diverged from subroutine output", passed, total)

        call destroy(sig, .true._i4, ier)
        deallocate(user_symbols)
    end subroutine test_analytical_reference

    !---------------------------------------------------------------------------
    ! 5. Indexing-Convention & SIMD-vs-Scalar Behavioral Checks
    !---------------------------------------------------------------------------
    subroutine test_simd_vs_scalar_indexing(passed, total)
        integer(kind=i4), intent(inout) :: passed, total
        type(pm_bb_cmplx_sinc_signal_c4_t) :: sig_sc, sig_sd
        real(kind=sp), allocatable :: user_symbols(:,:)
        integer(kind=i4), parameter :: N_SAMP = 40_i4
        integer(kind=i4), parameter :: N_K    = 3_i4
        real(kind=sp), parameter :: W0 = 2.0_sp, PH0 = 0.1_sp, N_CYC = 1.25_sp, AMP = 0.9_sp, PER = 1.1_sp
        integer(kind=i4) :: ier, i, j
        real(kind=sp) :: T_val, invT, invTc, max_err_sd, max_diff_idx
        complex(kind=sp) :: ref_sd
        logical :: ok

        call construct(sig_sc, N_SAMP, N_K, W0, PH0, N_CYC, AMP, PER, ier)
        call construct(sig_sd, N_SAMP, N_K, W0, PH0, N_CYC, AMP, PER, ier)
        allocate(user_symbols(N_K, N_SAMP))

        do i = 1, N_SAMP
            do j = 1, N_K
                user_symbols(j, i) = cos(0.15_sp * real(i + j, kind=sp))
            end do
        end do

        call generate_with_user_data(sig_sc, user_symbols, N_SAMP, N_K, ier)
        call generate_with_user_data_simd(sig_sd, user_symbols, N_SAMP, N_K, ier)

        ! Verify SIMD matches 0-based (ii = 0..n_T-1, jj = 0..n_K-1) analytical model
        T_val = real(N_SAMP, kind=sp)
        invTc = 1.0_sp / T_val
        invT  = PER / T_val
        max_err_sd = 0.0_sp
        do i = 1, N_SAMP
            ref_sd = (0.0_sp, 0.0_sp)
            do j = 1, N_K
                ref_sd = ref_sd + ref_sinc_pm_sample(AMP, N_CYC, real(i - 1, kind=sp), real(j - 1, kind=sp), &
                                                     T_val, invT, invTc, W0, PH0, user_symbols(j, i))
            end do
            max_err_sd = max(max_err_sd, abs(sig_sd%m_signal_samples(i) - ref_sd))
        end do
        ok = (ier == ERR_NONE) .and. (max_err_sd < TOL_SP)
        call assert_true(ok, "SIMD matches 0-based (ii, jj) indexing convention", &
                         "SIMD output failed 0-based indexing verification", passed, total)

        ! Verify expected behavioral offset between 1-based scalar and 0-based SIMD loops
        max_diff_idx = maxval(abs(sig_sc%m_signal_samples - sig_sd%m_signal_samples))
        ok = (max_diff_idx > 1.0e-3_sp)
        call assert_true(ok, "Scalar (1-based) vs SIMD (0-based) indexing offset detected cleanly", &
                         "Expected phase/time offset between 1-based and 0-based loops not observed", passed, total)

        call destroy(sig_sc, .true._i4, ier)
        call destroy(sig_sd, .true._i4, ier)
        deallocate(user_symbols)
    end subroutine test_simd_vs_scalar_indexing

    !---------------------------------------------------------------------------
    ! 6. Stochastic / Noisy Generation Across All Supported Distributions
    !---------------------------------------------------------------------------
    subroutine test_noisy_distributions(passed, total)
        integer(kind=i4), intent(inout) :: passed, total
        type(pm_bb_cmplx_sinc_signal_c4_t) :: sig_clean, sig_noisy
        type(cmplx_sinc_signal_c4_pdf_params_t) :: pdf_params
        real(kind=sp), allocatable :: user_symbols(:,:)
        integer(kind=i4), parameter :: N_SAMP = 64_i4
        integer(kind=i4), parameter :: N_K    = 2_i4
        character(len=32), parameter :: DISTROS(4) = [ &
            "random_normal_clamped           ", &
            "random_exponential_clamped      ", &
            "random_weibull_clamped          ", &
            "random_beta_clamped             " ]
        integer(kind=i4) :: ier, d, i
        real(kind=sp) :: max_env_err, diff_clean
        logical :: all_finite, ok

        pdf_params%random_weibull_a_r = 1.5_sp
        pdf_params%random_beta_aa_r   = 2.0_sp
        pdf_params%random_beta_bb_r   = 3.0_sp
        pdf_params%random_beta_first  = .true._i4

        call construct(sig_clean, N_SAMP, N_K, 3.0_sp, 0.2_sp, 1.5_sp, 1.0_sp, 1.0_sp, ier)
        call construct(sig_noisy, N_SAMP, N_K, 3.0_sp, 0.2_sp, 1.5_sp, 1.0_sp, 1.0_sp, ier)
        allocate(user_symbols(N_K, N_SAMP))
        user_symbols = 1.0_sp

        call generate_with_user_data(sig_clean, user_symbols, N_SAMP, N_K, ier)

        do d = 1, 4
            call generate_with_user_data_noisy(sig_noisy, pdf_params, user_symbols, &
                                               N_SAMP, N_K, trim(DISTROS(d)), ier)
            all_finite  = .true.
            max_env_err = 0.0_sp
            do i = 1, N_SAMP
                if (ieee_is_nan(real(sig_noisy%m_signal_samples(i))) .or. &
                    ieee_is_nan(aimag(sig_noisy%m_signal_samples(i))) .or. &
                    .not. ieee_is_finite(real(sig_noisy%m_signal_samples(i))) .or. &
                    .not. ieee_is_finite(aimag(sig_noisy%m_signal_samples(i)))) then
                    all_finite = .false.
                end if
                if (abs(sig_noisy%m_signal_samples(i)) > real(N_K, kind=sp) + TOL_SP) then
                    max_env_err = max(max_env_err, abs(sig_noisy%m_signal_samples(i)) - real(N_K, kind=sp))
                end if
            end do
            diff_clean = maxval(abs(sig_noisy%m_signal_samples - sig_clean%m_signal_samples))
            ok = (ier == ERR_NONE) .and. all_finite .and. (max_env_err == 0.0_sp) .and. (diff_clean > 1.0e-6_sp)
            call assert_true(ok, "Noisy generation valid & bounded: " // trim(DISTROS(d)), &
                             "Invalid error code, NaN/Inf, envelope violation, or zero perturbation", passed, total)
        end do

        ! Invalid distribution string trap
        call generate_with_user_data_noisy(sig_noisy, pdf_params, user_symbols, &
                                           N_SAMP, N_K, "invalid_distribution_name", ier)
        call assert_true(ier == ERR_INVALID_RV_ARG, "Noisy: Invalid distribution returns ERR_INVALID_RV_ARG", &
                         "Expected ERR_INVALID_RV_ARG (-14)", passed, total)

        call destroy(sig_clean, .true._i4, ier)
        call destroy(sig_noisy, .true._i4, ier)
        deallocate(user_symbols)
    end subroutine test_noisy_distributions

    !---------------------------------------------------------------------------
    ! 7. Defensive Error-Code Handling
    !---------------------------------------------------------------------------
    subroutine test_error_handling(passed, total)
        integer(kind=i4), intent(inout) :: passed, total
        type(pm_bb_cmplx_sinc_signal_c4_t) :: sig_unbuilt, sig_built
        type(cmplx_sinc_signal_c4_pdf_params_t) :: pdf_params
        real(kind=sp), allocatable :: sym_valid(:,:), sym_unalloc(:,:), sym_bad_dim(:,:)
        integer(kind=i4), parameter :: N_SAMP = 16_i4
        integer(kind=i4), parameter :: N_K    = 2_i4
        integer(kind=i4) :: ier

        allocate(sym_valid(N_K, N_SAMP))
        sym_valid = 1.0_sp

        ! 7a. Unbuilt object checks across all three generators
        call generate_with_user_data(sig_unbuilt, sym_valid, N_SAMP, N_K, ier)
        call assert_true(ier == ERR_UNBUILT, "Error trap: Scalar rejects unbuilt object (ERR_UNBUILT)", &
                         "Expected ERR_UNBUILT (-10)", passed, total)

        call generate_with_user_data_simd(sig_unbuilt, sym_valid, N_SAMP, N_K, ier)
        call assert_true(ier == ERR_UNBUILT, "Error trap: SIMD rejects unbuilt object (ERR_UNBUILT)", &
                         "Expected ERR_UNBUILT (-10)", passed, total)

        call generate_with_user_data_noisy(sig_unbuilt, pdf_params, sym_valid, N_SAMP, N_K, &
                                           "random_normal_clamped", ier)
        call assert_true(ier == ERR_UNBUILT, "Error trap: Noisy rejects unbuilt object (ERR_UNBUILT)", &
                         "Expected ERR_UNBUILT (-10)", passed, total)

        ! Construct valid object for remaining checks
        call construct(sig_built, N_SAMP, N_K, 2.0_sp, 0.0_sp, 1.0_sp, 1.0_sp, 1.0_sp, ier)

        ! 7b. Period T (n_T) mismatch
        call generate_with_user_data(sig_built, sym_valid, N_SAMP + 4_i4, N_K, ier)
        call assert_true(ier == ERR_PERIOD_T_MISMATCH, "Error trap: Scalar rejects n_T mismatch", &
                         "Expected ERR_PERIOD_T_MISMATCH (-12)", passed, total)

        call generate_with_user_data_simd(sig_built, sym_valid, N_SAMP + 4_i4, N_K, ier)
        call assert_true(ier == ERR_PERIOD_T_MISMATCH, "Error trap: SIMD rejects n_T mismatch", &
                         "Expected ERR_PERIOD_T_MISMATCH (-12)", passed, total)

        call generate_with_user_data_noisy(sig_built, pdf_params, sym_valid, N_SAMP + 4_i4, N_K, &
                                           "random_normal_clamped", ier)
        call assert_true(ier == ERR_PERIOD_T_MISMATCH, "Error trap: Noisy rejects n_T mismatch", &
                         "Expected ERR_PERIOD_T_MISMATCH (-12)", passed, total)

        ! 7c. Period K (n_K) mismatch
        call generate_with_user_data(sig_built, sym_valid, N_SAMP, N_K + 1_i4, ier)
        call assert_true(ier == ERR_PERIOD_K_MISMATCH, "Error trap: Scalar rejects n_K mismatch", &
                         "Expected ERR_PERIOD_K_MISMATCH (-13)", passed, total)

        call generate_with_user_data_noisy(sig_built, pdf_params, sym_valid, N_SAMP, N_K + 1_i4, &
                                           "random_normal_clamped", ier)
        call assert_true(ier == ERR_PERIOD_K_MISMATCH, "Error trap: Noisy rejects n_K mismatch", &
                         "Expected ERR_PERIOD_K_MISMATCH (-13)", passed, total)

        ! 7d. Unallocated user_symbols matrix
        call generate_with_user_data(sig_built, sym_unalloc, N_SAMP, N_K, ier)
        call assert_true(ier == ERR_NOT_ALLOCATED, "Error trap: Scalar rejects unallocated user_symbols", &
                         "Expected ERR_NOT_ALLOCATED (-9)", passed, total)

        call generate_with_user_data_noisy(sig_built, pdf_params, sym_unalloc, N_SAMP, N_K, &
                                           "random_normal_clamped", ier)
        call assert_true(ier == ERR_NOT_ALLOCATED, "Error trap: Noisy rejects unallocated user_symbols", &
                         "Expected ERR_NOT_ALLOCATED (-9)", passed, total)

        ! 7e. SIMD user_symbols dimension size checks
        allocate(sym_bad_dim(N_K - 1_i4, N_SAMP))
        call generate_with_user_data_simd(sig_built, sym_bad_dim, N_SAMP, N_K, ier)
        call assert_true(ier == ERR_USYM_DIM1_MISMATCH, "Error trap: SIMD rejects dim1 < n_K", &
                         "Expected ERR_USYM_DIM1_MISMATCH (-17)", passed, total)
        deallocate(sym_bad_dim)

        allocate(sym_bad_dim(N_K, N_SAMP - 1_i4))
        call generate_with_user_data_simd(sig_built, sym_bad_dim, N_SAMP, N_K, ier)
        call assert_true(ier == ERR_USYM_DIM2_MISMATCH, "Error trap: SIMD rejects dim2 < n_T", &
                         "Expected ERR_USYM_DIM2_MISMATCH (-18)", passed, total)
        deallocate(sym_bad_dim)

        call destroy(sig_built, .true._i4, ier)
        deallocate(sym_valid)
    end subroutine test_error_handling

    !---------------------------------------------------------------------------
    ! Master Test Suite Runner
    !---------------------------------------------------------------------------
    subroutine run_all_tests(passed_count, total_count)
        integer(kind=i4), intent(out) :: passed_count, total_count

        passed_count = 0_i4
        total_count  = 0_i4

        print *, "=================================================================="
        print *, " Running Test Suite: mod_pm_bb_cmplx_sinc_signal_c4"
        print *, "=================================================================="

        call test_constant_envelope(passed_count, total_count)
        call test_unmodulated_carrier(passed_count, total_count)
        call test_multi_symbol_modulation(passed_count, total_count)
        call test_analytical_reference(passed_count, total_count)
        call test_simd_vs_scalar_indexing(passed_count, total_count)
        call test_noisy_distributions(passed_count, total_count)
        call test_error_handling(passed_count, total_count)

        print *, "=================================================================="
        print '(A, I0, A, I0, A)', " Summary: ", passed_count, " / ", total_count, " tests passed."
        print *, "=================================================================="
    end subroutine run_all_tests

end module test_mod_pm_bb_cmplx_sinc_signal_c4

!===================================================================================85
!---------------------------- DESCRIPTION ------------------------------------------85
!
!          Program name: test_pm_bb_cmplx_sinc_signal_c4_driver
!
!          Purpose:
!                       Standalone driver program executing the functional unit test
!                       suite for mod_pm_bb_cmplx_sinc_signal_c4.
!
!===================================================================================85

program test_pm_bb_cmplx_sinc_signal_c4_driver
    use mod_kinds, only : i4
    use test_mod_pm_bb_cmplx_sinc_signal_c4, only : run_all_tests
    implicit none

    integer(kind=i4) :: passed, total

    call run_all_tests(passed, total)

    if (passed /= total) then
        error stop "One or more unit tests in test_mod_pm_bb_cmplx_sinc_signal_c4 failed."
    end if
end program test_pm_bb_cmplx_sinc_signal_c4_driver
