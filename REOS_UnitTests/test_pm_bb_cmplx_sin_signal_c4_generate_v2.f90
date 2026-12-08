!===================================================================================85
!---------------------------- DESCRIPTION ------------------------------------------85
!
!          Module  name: mod_test_pm_bb_cmplx_sin_signal_c4
!
!          Purpose:      Comprehensive functional test suite for:
!                          1) generate_with_user_data
!                          2) generate_with_user_data_simd
!                          3) generate_with_user_data_noisy
!                        from module mod_pm_bb_cmplx_sin_signal_c4.
!
!          Notes:        - Compilable Fortran 90 / Fortran 2003+ test module.
!                        - Uses realistic RF/communications signal scenarios:
!                          * Constant envelope verification (|s(t)| == 1 for K = 1)
!                          * Unmodulated carrier verification (zero symbols -> pure tone)
!                          * Multi-symbol QPSK/BPSK/PAM phase modulation & superposition
!                          * Analytical reference comparison against direct formula
!                          * Indexing-convention & SIMD-vs-scalar behavioral checks
!                          * Stochastic/noisy generation across all supported distributions
!                            (normal, exponential, Weibull, beta) + invalid distribution trap
!                          * Defensive error-code handling (uninitialized, dimension mismatch,
!                            unallocated symbol matrix)
!
!===================================================================================85

#if 0
    ICC and ifort commands
    icc -c -std=c99 GMS_intrinsics_wrappers.c
    ifort -o test_pm_bb_cmplx_sin_signal_c4_generate_v2 -fp-model fast=2 -ftz -O3 -ggdb  -march=skylake-avx512 \
     -fopenmp -qopenmp -fpp -falign-functions=32 -warn all -qopt-report=5  GMS_kinds.f90  GMS_intrinsics_wrappers.o GMS_rand_distributions.f90 GMS_pm_bb_cmplx_sin_signal_c4.f90 test_pm_bb_cmplx_sin_signal_c4_generate_v2.f90
    -------------------------------------------------------------------------------------------------------------------------------------------------
    ifx -o test_pm_bb_cmplx_sin_signal_c4_generate_v2 -fp-model fast=2 -ftz -O3  -march=skylake-avx512 -mtune=skylake-avx512 -warn all -fopenmp -qopenmp -fpp -falign-functions=32 -qopt-report=3 \ 
     GMS_kinds.f90  GMS_intrinsics_wrappers.o GMS_rand_distributions.f90 GMS_pm_bb_cmplx_sin_signal_c4.f90 test_pm_bb_cmplx_sin_signal_c4_generate_v2.f90

    For assembly only:
    ifort -S  test_pm_bb_cmplx_sin_signal_c4_generate_v2 -fp-model fast=2 -ftz -O3 -ggdb  -march=skylake-avx512 \
     -fopenmp -qopenmp -fpp -falign-functions=32 -qopt-report=5 GMS_kinds.f90  GMS_intrinsics_wrappers.o GMS_rand_distributions.f90 GMS_pm_bb_cmplx_sin_signal_c4.f90 test_pm_bb_cmplx_sin_signal_c4_generate_v2.f90
#endif

module mod_test_pm_bb_cmplx_sin_signal_c4
    use mod_kinds, only : i4, sp
    use mod_pm_bb_cmplx_sin_signal_c4
    implicit none
    private

    public :: run_all_pm_bb_cmplx_sin_signal_c4_tests

    real(kind=sp), parameter :: PI_SP     = 3.14159265358979323846264338328_sp
    real(kind=sp), parameter :: TWO_PI_SP = 6.283185307179586476925286766559_sp
    real(kind=sp), parameter :: TOL_SP    = 1.0e-5_sp

contains

    subroutine assert_true(cond, test_name, detail, n_pass, n_fail)
        logical,          intent(in)    :: cond
        character(len=*), intent(in)    :: test_name
        character(len=*), intent(in)    :: detail
        integer(kind=i4), intent(inout) :: n_pass
        integer(kind=i4), intent(inout) :: n_fail

        if (cond) then
            n_pass = n_pass + 1_i4
            print '(A,A,A,A)', "  [PASS] ", trim(test_name), " - ", trim(detail)
        else
            n_fail = n_fail + 1_i4
            print '(A,A,A,A)', "  [FAIL] ", trim(test_name), " - ", trim(detail)
        end if
    end subroutine assert_true

    subroutine init_signal_zeroed(sig)
        type(pm_bb_cmplx_sin_signal_c4_t), intent(inout) :: sig
        sig%m_nsamples    = 0_i4
        sig%m_nK          = 0_i4
        sig%m_w0          = 0.0_sp
        sig%m_ph          = 0.0_sp
        sig%m_n           = 0.0_sp
        sig%m_A           = 0.0_sp
        sig%m_P           = 0.0_sp
        sig%m_build_state = .false.
        if (allocated(sig%m_signal_samples)) deallocate(sig%m_signal_samples)
    end subroutine init_signal_zeroed

    subroutine run_all_pm_bb_cmplx_sin_signal_c4_tests(total_passed, total_failed)
        integer(kind=i4), intent(out), optional :: total_passed
        integer(kind=i4), intent(out), optional :: total_failed
        integer(kind=i4) :: n_pass, n_fail

        n_pass = 0_i4
        n_fail = 0_i4

        print *, "========================================================================="
        print *, " RUNNING FUNCTIONAL TEST SUITE: mod_pm_bb_cmplx_sin_signal_c4"
        print *, "========================================================================="

        call test_constant_envelope_single_component(n_pass, n_fail)
        call test_unmodulated_carrier_zero_symbols(n_pass, n_fail)
        call test_multisymbol_bpsk_qpsk_pam_superposition(n_pass, n_fail)
        call test_analytical_reference_comparison(n_pass, n_fail)
        call test_indexing_and_simd_vs_scalar_behavior(n_pass, n_fail)
        call test_noisy_generation_distributions(n_pass, n_fail)
        call test_defensive_error_handling(n_pass, n_fail)

        print *, "========================================================================="
        print '(A,I4,A,I4)', " SUMMARY -> PASSED: ", n_pass, " | FAILED: ", n_fail
        print *, "========================================================================="

        if (present(total_passed)) total_passed = n_pass
        if (present(total_failed)) total_failed = n_fail
    end subroutine run_all_pm_bb_cmplx_sin_signal_c4_tests

    !---------------------------------------------------------------------------
    ! 1) Constant envelope verification: |s(t)| == 1 for single-component (K=1)
    !---------------------------------------------------------------------------
    subroutine test_constant_envelope_single_component(n_pass, n_fail)
        integer(kind=i4), intent(inout) :: n_pass, n_fail
        type(pm_bb_cmplx_sin_signal_c4_t) :: sig
        real(kind=sp), allocatable :: syms(:,:)
        integer(kind=i4), parameter :: N_T = 256_i4
        integer(kind=i4), parameter :: N_K = 1_i4
        integer(kind=i4) :: i, ier
        real(kind=sp) :: mag, max_err_scalar, max_err_simd

        print *, "--- Test 1: Constant Envelope Verification (K = 1) ---"
        call init_signal_zeroed(sig)
        call construct(sig, N_T, N_K, 16.0_sp, 0.35_sp, 4.0_sp, 1.25_sp, 2.0_sp, ier)
        call assert_true(ier == 0_i4, "construct_K1", "Construct K=1 signal object", n_pass, n_fail)

        allocate(syms(N_K, N_T))
        do i = 1_i4, N_T
            syms(1, i) = cos(TWO_PI_SP * 3.0_sp * real(i - 1_i4, kind=sp) / real(N_T, kind=sp))
        end do

        call generate_with_user_data(sig, syms, N_T, N_K, ier)
        max_err_scalar = 0.0_sp
        do i = 1_i4, N_T
            mag = abs(sig%m_signal_samples(i))
            max_err_scalar = max(max_err_scalar, abs(mag - 1.0_sp))
        end do
        call assert_true(ier == 0_i4 .and. max_err_scalar < TOL_SP, &
            "const_env_scalar", "Unit magnitude |s(t)| == 1 across all samples", n_pass, n_fail)

        call generate_with_user_data_simd(sig, syms, N_T, N_K, ier)
        max_err_simd = 0.0_sp
        do i = 1_i4, N_T
            mag = abs(sig%m_signal_samples(i))
            max_err_simd = max(max_err_simd, abs(mag - 1.0_sp))
        end do
        call assert_true(ier == 0_i4 .and. max_err_simd < TOL_SP, &
            "const_env_simd", "SIMD unit magnitude |s(t)| == 1 across all samples", n_pass, n_fail)

        deallocate(syms)
        call destroy(sig, .true., ier)
    end subroutine test_constant_envelope_single_component

    !---------------------------------------------------------------------------
    ! 2) Unmodulated carrier verification: zero symbols -> pure complex tone
    !---------------------------------------------------------------------------
    subroutine test_unmodulated_carrier_zero_symbols(n_pass, n_fail)
        integer(kind=i4), intent(inout) :: n_pass, n_fail
        type(pm_bb_cmplx_sin_signal_c4_t) :: sig
        real(kind=sp), allocatable :: syms(:,:)
        integer(kind=i4), parameter :: N_T = 128_i4
        integer(kind=i4), parameter :: N_K = 4_i4
        real(kind=sp),    parameter :: W0  = 8.0_sp
        real(kind=sp),    parameter :: PH  = 0.5_sp
        integer(kind=i4) :: i, ier
        real(kind=sp) :: t_i, invTc, theta, max_err
        complex(kind=sp) :: expected_tone

        print *, "--- Test 2: Unmodulated Carrier Verification (Zero Symbols) ---"
        call init_signal_zeroed(sig)
        call construct(sig, N_T, N_K, W0, PH, 2.0_sp, 1.5_sp, 1.0_sp, ier)

        allocate(syms(N_K, N_T))
        syms = 0.0_sp

        ! Scalar path uses 1-based time index t_i = real(i)
        call generate_with_user_data(sig, syms, N_T, N_K, ier)
        invTc   = 1.0_sp / real(N_T, kind=sp)
        max_err = 0.0_sp
        do i = 1_i4, N_T
            t_i           = real(i, kind=sp)
            theta         = PH + TWO_PI_SP * W0 * t_i * invTc
            expected_tone = real(N_K, kind=sp) * cmplx(cos(theta), -sin(theta), kind=sp)
            max_err       = max(max_err, abs(sig%m_signal_samples(i) - expected_tone))
        end do
        call assert_true(ier == 0_i4 .and. max_err < TOL_SP, &
            "unmod_carrier_scalar", "Zero symbols yield coherent sum K * exp(-j*(ph + 2*pi*w0*t/T))", n_pass, n_fail)

        ! SIMD path uses 0-based time index t_i = real(ii) for ii = 0..N_T-1
        call generate_with_user_data_simd(sig, syms, N_T, N_K, ier)
        max_err = 0.0_sp
        do i = 1_i4, N_T
            t_i           = real(i - 1_i4, kind=sp)
            theta         = PH + TWO_PI_SP * W0 * t_i * invTc
            expected_tone = real(N_K, kind=sp) * cmplx(cos(theta), -sin(theta), kind=sp)
            max_err       = max(max_err, abs(sig%m_signal_samples(i) - expected_tone))
        end do
        call assert_true(ier == 0_i4 .and. max_err < TOL_SP, &
            "unmod_carrier_simd", "SIMD zero symbols yield coherent pure tone with 0-based t_i", n_pass, n_fail)

        deallocate(syms)
        call destroy(sig, .true., ier)
    end subroutine test_unmodulated_carrier_zero_symbols

    !---------------------------------------------------------------------------
    ! 3) Multi-symbol BPSK / QPSK / PAM phase modulation & superposition
    !---------------------------------------------------------------------------
    subroutine test_multisymbol_bpsk_qpsk_pam_superposition(n_pass, n_fail)
        integer(kind=i4), intent(inout) :: n_pass, n_fail
        type(pm_bb_cmplx_sin_signal_c4_t) :: sig_multi
        real(kind=sp), allocatable :: sym_k1(:,:), sym_k2(:,:), sym_multi(:,:)
        integer(kind=i4), parameter :: N_T = 64_i4
        integer(kind=i4), parameter :: N_K = 3_i4
        integer(kind=i4) :: i, ier
        real(kind=sp) :: bpsk_val, qpsk_phase_val, pam4_val, max_err
        complex(kind=sp) :: c_k1(N_T), c_k2(N_T), c_k3(N_T), superposed

        print *, "--- Test 3: Multi-Symbol BPSK / QPSK / PAM Superposition ---"

        call init_signal_zeroed(sig_multi)
        call construct(sig_multi, N_T, N_K, 6.0_sp, 0.1_sp, 3.0_sp, 0.8_sp, 1.5_sp, ier)

        allocate(sym_k1(N_K, N_T), sym_k2(N_K, N_T), sym_multi(N_K, N_T))
        sym_k1    = 0.0_sp
        sym_k2    = 0.0_sp
        sym_multi = 0.0_sp

        do i = 1_i4, N_T
            ! Component 1: BPSK symbols {-1.0, +1.0}
            if (mod(i, 2_i4) == 0_i4) then
                bpsk_val = 1.0_sp
            else
                bpsk_val = -1.0_sp
            end if

            ! Component 2: QPSK-equivalent phase multipliers {-0.75, -0.25, +0.25, +0.75}
            select case (mod(i - 1_i4, 4_i4))
            case (0_i4)
                qpsk_phase_val = -0.75_sp
            case (1_i4)
                qpsk_phase_val = -0.25_sp
            case (2_i4)
                qpsk_phase_val =  0.25_sp
            case default
                qpsk_phase_val =  0.75_sp
            end select

            ! Component 3: 4-PAM symbols {-3.0, -1.0, +1.0, +3.0} / 3.0
            pam4_val = real(2_i4 * mod(i, 4_i4) - 3_i4, kind=sp) / 3.0_sp

            sym_k1(1, i)    = bpsk_val
            sym_k2(2, i)    = qpsk_phase_val
            sym_multi(1, i) = bpsk_val
            sym_multi(2, i) = qpsk_phase_val
            sym_multi(3, i) = pam4_val
        end do

        ! When a component has sym=0, it still contributes an unmodulated carrier exp(-j*theta_c).
        ! Thus s(sym1, sym2, sym3) = s(sym1, 0, 0) + s(0, sym2, 0) + s(0, 0, sym3) - 2 * exp(-j*theta_c)
        ! where s(0, 0, 0) = 3 * exp(-j*theta_c).
        call generate_with_user_data(sig_multi, sym_k1, N_T, N_K, ier)
        c_k1 = sig_multi%m_signal_samples

        call generate_with_user_data(sig_multi, sym_k2, N_T, N_K, ier)
        c_k2 = sig_multi%m_signal_samples

        sym_k1 = 0.0_sp
        sym_k1(3, :) = sym_multi(3, :)
        call generate_with_user_data(sig_multi, sym_k1, N_T, N_K, ier)
        c_k3 = sig_multi%m_signal_samples

        sym_k1 = 0.0_sp
        call generate_with_user_data(sig_multi, sym_k1, N_T, N_K, ier)

        max_err = 0.0_sp
        do i = 1_i4, N_T
            superposed = c_k1(i) + c_k2(i) + c_k3(i) - (2.0_sp / 3.0_sp) * sig_multi%m_signal_samples(i)
            c_k1(i)    = superposed
        end do

        call generate_with_user_data(sig_multi, sym_multi, N_T, N_K, ier)
        do i = 1_i4, N_T
            max_err = max(max_err, abs(sig_multi%m_signal_samples(i) - c_k1(i)))
        end do

        call assert_true(ier == 0_i4 .and. max_err < TOL_SP, &
            "bpsk_qpsk_pam_superposition", "Linear superposition holds across BPSK/QPSK/4-PAM components", n_pass, n_fail)

        deallocate(sym_k1, sym_k2, sym_multi)
        call destroy(sig_multi, .true., ier)
    end subroutine test_multisymbol_bpsk_qpsk_pam_superposition

    !---------------------------------------------------------------------------
    ! 4) Analytical reference comparison against direct mathematical formula
    !---------------------------------------------------------------------------
    subroutine test_analytical_reference_comparison(n_pass, n_fail)
        integer(kind=i4), intent(inout) :: n_pass, n_fail
        type(pm_bb_cmplx_sin_signal_c4_t) :: sig
        real(kind=sp), allocatable :: syms(:,:)
        integer(kind=i4), parameter :: N_T = 64_i4
        integer(kind=i4), parameter :: N_K = 3_i4
        real(kind=sp),    parameter :: W0  = 5.0_sp
        real(kind=sp),    parameter :: PH  = -0.4_sp
        real(kind=sp),    parameter :: NC  = 2.0_sp
        real(kind=sp),    parameter :: AMP = 0.9_sp
        real(kind=sp),    parameter :: PER = 1.25_sp
        integer(kind=i4) :: i, j, ier
        real(kind=sp) :: T, t_i, k_j, arg, pm, theta_c, total_phase, max_err
        complex(kind=sp) :: ref_sum

        print *, "--- Test 4: Analytical Reference Formula Comparison ---"
        call init_signal_zeroed(sig)
        call construct(sig, N_T, N_K, W0, PH, NC, AMP, PER, ier)

        allocate(syms(N_K, N_T))
        do i = 1_i4, N_T
            do j = 1_i4, N_K
                syms(j, i) = sin(0.17_sp * real(i * j, kind=sp))
            end do
        end do

        call generate_with_user_data(sig, syms, N_T, N_K, ier)

        ! Direct complex exponential identity:
        ! (cos(pm)*cos(wc) - sin(pm)*sin(wc)) - j*(sin(pm)*cos(wc) + cos(pm)*sin(wc))
        !   = cos(wc + pm) - j*sin(wc + pm) = exp(-j * (wc + pm))
        T       = real(N_T, kind=sp)
        max_err = 0.0_sp
        do i = 1_i4, N_T
            t_i     = real(i, kind=sp)
            theta_c = PH + TWO_PI_SP * W0 * t_i / T
            ref_sum = (0.0_sp, 0.0_sp)
            do j = 1_i4, N_K
                k_j         = real(j, kind=sp)
                arg         = t_i - k_j * T
                pm          = AMP * sin(NC * PI_SP * arg * (PER / T)) * syms(j, i)
                total_phase = theta_c + pm
                ref_sum     = ref_sum + cmplx(cos(total_phase), -sin(total_phase), kind=sp)
            end do
            max_err = max(max_err, abs(sig%m_signal_samples(i) - ref_sum))
        end do

        call assert_true(ier == 0_i4 .and. max_err < TOL_SP, &
            "analytical_identity", "Matches sum_k exp(-j*(theta_c + pm_k)) within FP32 tolerance", n_pass, n_fail)

        deallocate(syms)
        call destroy(sig, .true., ier)
    end subroutine test_analytical_reference_comparison

    !---------------------------------------------------------------------------
    ! 5) Indexing-convention & SIMD-vs-scalar behavioral checks
    !---------------------------------------------------------------------------
    subroutine test_indexing_and_simd_vs_scalar_behavior(n_pass, n_fail)
        integer(kind=i4), intent(inout) :: n_pass, n_fail
        type(pm_bb_cmplx_sin_signal_c4_t) :: sig_scalar, sig_simd
        real(kind=sp), allocatable :: syms_base(:,:), syms_oversized(:,:)
        integer(kind=i4), parameter :: N_T = 32_i4
        integer(kind=i4), parameter :: N_K = 4_i4
        integer(kind=i4) :: i, j, ier1, ier2
        real(kind=sp) :: max_diff_shifted, max_diff_oversized
        complex(kind=sp) :: ref_simd_0based(N_T)

        print *, "--- Test 5: Indexing Convention & SIMD-vs-Scalar Checks ---"
        call init_signal_zeroed(sig_scalar)
        call init_signal_zeroed(sig_simd)
        call construct(sig_scalar, N_T, N_K, 4.0_sp, 0.25_sp, 2.0_sp, 0.7_sp, 1.0_sp, ier1)
        call construct(sig_simd,   N_T, N_K, 4.0_sp, 0.25_sp, 2.0_sp, 0.7_sp, 1.0_sp, ier2)

        allocate(syms_base(N_K, N_T))
        do i = 1_i4, N_T
            do j = 1_i4, N_K
                syms_base(j, i) = real(j, kind=sp) * 0.25_sp - 0.5_sp + 0.05_sp * real(i, kind=sp)
            end do
        end do

        ! generate_with_user_data uses 1-based t_i=1..N_T and k_j=1..N_K (arg = i - j*T),
        ! whereas generate_with_user_data_simd uses 0-based t_i=0..N_T-1 and k_j=0..N_K-1 (arg = (i-1) - (j-1)*T).
        call generate_with_user_data(sig_scalar, syms_base, N_T, N_K, ier1)
        call generate_with_user_data_simd(sig_simd, syms_base, N_T, N_K, ier2)

        ! Verify SIMD matches its exact 0-based analytical model
        max_diff_shifted = 0.0_sp
        do i = 1_i4, N_T
            ref_simd_0based(i) = (0.0_sp, 0.0_sp)
            do j = 1_i4, N_K
                ref_simd_0based(i) = ref_simd_0based(i) + cmplx( &
                    cos(0.25_sp + TWO_PI_SP * 4.0_sp * real(i - 1_i4, kind=sp) / real(N_T, kind=sp) + &
                        0.7_sp * sin(2.0_sp * PI_SP * (real(i - 1_i4, kind=sp) - real(j - 1_i4, kind=sp) * real(N_T, kind=sp)) * &
                        (1.0_sp / real(N_T, kind=sp))) * syms_base(j, i)), &
                   -sin(0.25_sp + TWO_PI_SP * 4.0_sp * real(i - 1_i4, kind=sp) / real(N_T, kind=sp) + &
                        0.7_sp * sin(2.0_sp * PI_SP * (real(i - 1_i4, kind=sp) - real(j - 1_i4, kind=sp) * real(N_T, kind=sp)) * &
                        (1.0_sp / real(N_T, kind=sp))) * syms_base(j, i)), kind=sp)
            end do
            max_diff_shifted = max(max_diff_shifted, abs(sig_simd%m_signal_samples(i) - ref_simd_0based(i)))
        end do

        call assert_true(ier1 == 0_i4 .and. ier2 == 0_i4 .and. max_diff_shifted < TOL_SP, &
            "simd_0based_indexing", "SIMD kernel strictly obeys 0-based (ii, jj) grid indexing", n_pass, n_fail)

        ! Verify SIMD accepts oversized symbol matrix (size >= n_K, n_T) and reads only (1:N_K, 1:N_T)
        allocate(syms_oversized(N_K + 3_i4, N_T + 5_i4))
        syms_oversized = 99.0_sp
        syms_oversized(1:N_K, 1:N_T) = syms_base(1:N_K, 1:N_T)

        call generate_with_user_data_simd(sig_scalar, syms_oversized, N_T, N_K, ier1)
        max_diff_oversized = maxval(abs(sig_scalar%m_signal_samples - sig_simd%m_signal_samples))
        call assert_true(ier1 == 0_i4 .and. max_diff_oversized < TOL_SP, &
            "simd_oversized_symbols", "SIMD reads exact (1:n_K, 1:n_T) submatrix from oversized buffer", n_pass, n_fail)

        deallocate(syms_base, syms_oversized)
        call destroy(sig_scalar, .true., ier1)
        call destroy(sig_simd,   .true., ier2)
    end subroutine test_indexing_and_simd_vs_scalar_behavior

    !---------------------------------------------------------------------------
    ! 6) Stochastic/noisy generation across all supported distributions + invalid trap
    !---------------------------------------------------------------------------
    subroutine test_noisy_generation_distributions(n_pass, n_fail)
        integer(kind=i4), intent(inout) :: n_pass, n_fail
        type(pm_bb_cmplx_sin_signal_c4_t)      :: sig_clean, sig_noisy
        type(cmplx_sin_signal_c4_pdf_params_t) :: pdf_params
        real(kind=sp), allocatable :: syms(:,:)
        integer(kind=i4), parameter :: N_T = 128_i4
        integer(kind=i4), parameter :: N_K = 2_i4
        integer(kind=i4) :: ier
        real(kind=sp) :: diff_norm, max_env_err
        character(len=32) :: distros(4)
        integer(kind=i4) :: d

        print *, "--- Test 6: Stochastic / Noisy Generation & Invalid Distribution Trap ---"
        call init_signal_zeroed(sig_clean)
        call init_signal_zeroed(sig_noisy)
        call construct(sig_clean, N_T, N_K, 10.0_sp, 0.0_sp, 2.0_sp, 1.0_sp, 1.0_sp, ier)
        call construct(sig_noisy, N_T, N_K, 10.0_sp, 0.0_sp, 2.0_sp, 1.0_sp, 1.0_sp, ier)

        allocate(syms(N_K, N_T))
        syms = 1.0_sp

        call generate_with_user_data(sig_clean, syms, N_T, N_K, ier)

        ! Initialize PDF parameters for Weibull & Beta
        pdf_params%random_weibull_a_r = 1.5_sp
        pdf_params%random_weibull_a_i = 1.5_sp
        pdf_params%random_beta_aa_r   = 2.0_sp
        pdf_params%random_beta_aa_i   = 2.0_sp
        pdf_params%random_beta_bb_r   = 5.0_sp
        pdf_params%random_beta_bb_i   = 5.0_sp
        pdf_params%random_beta_first  = .true.

        distros(1) = "random_normal_clamped"
        distros(2) = "random_exponential_clamped"
        distros(3) = "random_weibull_clamped"
        distros(4) = "random_beta_clamped"

        do d = 1_i4, 4_i4
            call generate_with_user_data_noisy(sig_noisy, pdf_params, syms, N_T, N_K, trim(distros(d)), ier)
            diff_norm   = sum(abs(sig_noisy%m_signal_samples - sig_clean%m_signal_samples))
            ! Since phase noise perturbs instantaneous phase only, each K=2 sample has |s(t)| <= 2.0
            max_env_err = maxval(abs(sig_noisy%m_signal_samples))
            call assert_true(ier == 0_i4 .and. diff_norm > 0.0_sp .and. max_env_err <= 2.0_sp + TOL_SP, &
                "noisy_" // trim(distros(d)), "Generated bounded noisy PM waveform with ier == 0", n_pass, n_fail)
        end do

        ! Invalid distribution string must return ier = -6
        call generate_with_user_data_noisy(sig_noisy, pdf_params, syms, N_T, N_K, "invalid_distribution_name", ier)
        call assert_true(ier == -6_i4, &
            "noisy_invalid_distro", "Unsupported distribution returns error code ier == -6", n_pass, n_fail)

        deallocate(syms)
        call destroy(sig_clean, .true., ier)
        call destroy(sig_noisy, .true., ier)
    end subroutine test_noisy_generation_distributions

    !---------------------------------------------------------------------------
    ! 7) Defensive error-code handling across all 3 generation routines
    !---------------------------------------------------------------------------
    subroutine test_defensive_error_handling(n_pass, n_fail)
        integer(kind=i4), intent(inout) :: n_pass, n_fail
        type(pm_bb_cmplx_sin_signal_c4_t)      :: sig_uninit, sig_valid
        type(cmplx_sin_signal_c4_pdf_params_t) :: pdf_params
        real(kind=sp), allocatable :: syms_unalloc(:,:), syms_valid(:,:)
        integer(kind=i4), parameter :: N_T = 16_i4
        integer(kind=i4), parameter :: N_K = 2_i4
        integer(kind=i4) :: ier

        print *, "--- Test 7: Defensive Error-Code Handling ---"
        call init_signal_zeroed(sig_uninit)
        call init_signal_zeroed(sig_valid)

        allocate(syms_valid(N_K, N_T))
        syms_valid = 0.5_sp

        ! Case A: Uninitialized signal object (m_build_state == .false.) -> ier == -1
        call generate_with_user_data(sig_uninit, syms_valid, N_T, N_K, ier)
        call assert_true(ier == -1_i4, "err_uninit_scalar", "Uninitialized object returns ier == -1", n_pass, n_fail)

        call generate_with_user_data_simd(sig_uninit, syms_valid, N_T, N_K, ier)
        call assert_true(ier == -1_i4, "err_uninit_simd", "SIMD uninitialized object returns ier == -1", n_pass, n_fail)

        call generate_with_user_data_noisy(sig_uninit, pdf_params, syms_valid, N_T, N_K, "random_normal_clamped", ier)
        call assert_true(ier == -1_i4, "err_uninit_noisy", "Noisy uninitialized object returns ier == -1", n_pass, n_fail)

        ! Case B: Valid signal object, but corrupted/deallocated m_signal_samples -> ier == -2
        call construct(sig_valid, N_T, N_K, 4.0_sp, 0.0_sp, 1.0_sp, 1.0_sp, 1.0_sp, ier)
        deallocate(sig_valid%m_signal_samples)

        call generate_with_user_data(sig_valid, syms_valid, N_T, N_K, ier)
        call assert_true(ier == -2_i4, "err_dealloc_buf_scalar", "Unallocated sample buffer returns ier == -2", n_pass, n_fail)

        call generate_with_user_data_simd(sig_valid, syms_valid, N_T, N_K, ier)
        call assert_true(ier == -2_i4, "err_dealloc_buf_simd", "SIMD unallocated sample buffer returns ier == -2", n_pass, n_fail)

        call generate_with_user_data_noisy(sig_valid, pdf_params, syms_valid, N_T, N_K, "random_normal_clamped", ier)
        call assert_true(ier == -2_i4, "err_dealloc_buf_noisy", "Noisy unallocated sample buffer returns ier == -2", n_pass, n_fail)

        ! Re-construct valid object for dimension & symbol matrix checks
        sig_valid%m_build_state = .false.
        call construct(sig_valid, N_T, N_K, 4.0_sp, 0.0_sp, 1.0_sp, 1.0_sp, 1.0_sp, ier)

        ! Case C: n_T mismatch -> ier == -3
        call generate_with_user_data(sig_valid, syms_valid, N_T + 1_i4, N_K, ier)
        call assert_true(ier == -3_i4, "err_nT_mismatch_scalar", "n_T mismatch returns ier == -3", n_pass, n_fail)

        call generate_with_user_data_simd(sig_valid, syms_valid, N_T + 1_i4, N_K, ier)
        call assert_true(ier == -3_i4, "err_nT_mismatch_simd", "SIMD n_T mismatch returns ier == -3", n_pass, n_fail)

        call generate_with_user_data_noisy(sig_valid, pdf_params, syms_valid, N_T + 1_i4, N_K, "random_normal_clamped", ier)
        call assert_true(ier == -3_i4, "err_nT_mismatch_noisy", "Noisy n_T mismatch returns ier == -3", n_pass, n_fail)

        ! Case D: n_K mismatch -> ier == -4 (scalar/noisy) or ier == -3 (SIMD)
        call generate_with_user_data(sig_valid, syms_valid, N_T, N_K + 1_i4, ier)
        call assert_true(ier == -4_i4, "err_nK_mismatch_scalar", "n_K mismatch returns ier == -4", n_pass, n_fail)

        call generate_with_user_data_simd(sig_valid, syms_valid, N_T, N_K + 1_i4, ier)
        call assert_true(ier == -3_i4, "err_nK_mismatch_simd", "SIMD n_K mismatch returns ier == -3", n_pass, n_fail)

        call generate_with_user_data_noisy(sig_valid, pdf_params, syms_valid, N_T, N_K + 1_i4, "random_normal_clamped", ier)
        call assert_true(ier == -4_i4, "err_nK_mismatch_noisy", "Noisy n_K mismatch returns ier == -4", n_pass, n_fail)

        ! Case E: Unallocated user_symbols matrix -> ier == -5 (scalar/noisy)
        call generate_with_user_data(sig_valid, syms_unalloc, N_T, N_K, ier)
        call assert_true(ier == -5_i4, "err_unalloc_syms_scalar", "Unallocated user_symbols returns ier == -5", n_pass, n_fail)

        call generate_with_user_data_noisy(sig_valid, pdf_params, syms_unalloc, N_T, N_K, "random_normal_clamped", ier)
        call assert_true(ier == -5_i4, "err_unalloc_syms_noisy", "Noisy unallocated user_symbols returns ier == -5", n_pass, n_fail)

        ! Case F: Undersized allocated user_symbols in SIMD -> ier == -5
        deallocate(syms_valid)
        allocate(syms_valid(N_K - 1_i4, N_T))
        call generate_with_user_data_simd(sig_valid, syms_valid, N_T, N_K, ier)
        call assert_true(ier == -5_i4, "err_undersized_syms_simd", "SIMD undersized user_symbols returns ier == -5", n_pass, n_fail)

        deallocate(syms_valid)
        call destroy(sig_valid, .true., ier)
    end subroutine test_defensive_error_handling

end module mod_test_pm_bb_cmplx_sin_signal_c4

program main
    use mod_kinds, only : i4
    use mod_test_pm_bb_cmplx_sin_signal_c4, only : run_all_pm_bb_cmplx_sin_signal_c4_tests
    implicit none

    integer(kind=i4) :: total_passed
    integer(kind=i4) :: total_failed

    print *, "======================================================================"
    print *, " Running Functional Test Suite: mod_pm_bb_cmplx_sin_signal_c4"
    print *, "======================================================================"

    call run_all_pm_bb_cmplx_sin_signal_c4_tests(total_passed, total_failed)

    print *, "======================================================================"
    print *, " Test Execution Complete"
    print *, "   Passed : ", total_passed
    print *, "   Failed : ", total_failed
    print *, "======================================================================"

    if (total_failed /= 0_i4) then
        error stop 1
    end if

end program main
