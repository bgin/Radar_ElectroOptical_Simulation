#include "GMS_config.fpp"

#if 0
ifort -o test_AM_broadband_signal_generate_v1 -fp-model fast=2 -ftz -O3 -ggdb  -march=skylake-avx512 \
     -fopenmp -qopenmp -fpp -falign-functions=32 -qopt-report=5 GMS_kinds.f90  GMS_intrinsics_wrappers.o GMS_rand_distributions.f90 GMS_AM_broadband_signal.f90 test_AM_broadband_signal_generate_v1.f90
#endif 

module mod_test_AM_broadband_signal_v1

    use mod_kinds, only : i1, i4, i8, sp
    use mod_AM_broadband_signal
    implicit none
    public

    real(kind=sp), parameter :: PI     = 3.14159265358979323846264338328_sp
    real(kind=sp), parameter :: TWO_PI = 6.283185307179586476925286766559_sp

contains

    subroutine report_test(test_name, passed, n_passed, n_failed, detail)
        character(len=*), intent(in)           :: test_name
        logical,          intent(in)           :: passed
        integer(kind=i4), intent(inout)        :: n_passed
        integer(kind=i4), intent(inout)        :: n_failed
        character(len=*), intent(in), optional :: detail

        if (passed) then
            n_passed = n_passed + 1_i4
            write(*, '(A,A)') "[PASS] ", trim(test_name)
        else
            n_failed = n_failed + 1_i4
            write(*, '(A,A)') "[FAIL] ", trim(test_name)
            if (present(detail)) then
                write(*, '(A,A)') "       Detail: ", trim(detail)
            end if
        end if
    end subroutine report_test

    !---------------------------------------------------------------------------
    ! Test 1: Normalized Pulse Envelope Energy (Makarov & Tsikin Ch. 2)
    ! Analytical normalized energies on tau in [0, 1] for |A0| = 1:
    !   - Half-sine:      int_0^1 sin^2(pi*tau) dtau = 1/2 = 0.500000
    !   - Sine-squared:   int_0^1 sin^4(pi*tau) dtau = 3/8 = 0.375000
    !   - Trapezoidal (alpha = 0.25):
    !                     2*(alpha/3) + (1 - 2*alpha) = 1 - 4*alpha/3 = 2/3 = 0.666667
    !---------------------------------------------------------------------------
    subroutine test_envelope_energy(n_passed, n_failed)
        integer(kind=i4), intent(inout) :: n_passed
        integer(kind=i4), intent(inout) :: n_failed

        integer(kind=i4), parameter :: baude_rate = 24_i4
        integer(kind=i4), parameter :: Ns = 1_i4, Ne = 24_i4
        integer(kind=i4), parameter :: Ts = 0_i4, Te = 4095_i4
        real(kind=sp),    parameter :: tol = 5.0e-4_sp
        character(len=64),parameter  :: header = "[TEST #1: envelope_energy -- START]"
        character(len=64),parameter  :: footer = "[TEST #1: envelope_energy -- END]"
        real(kind=sp)    :: code_seq(1:baude_rate)
        complex(kind=sp) :: carrier(Ts:Te), complex_env(Ts:Te), signal(Ts:Te)
        complex(kind=sp) :: samples(Ns:Ne, Ts:Te)
        real(kind=sp)    :: carrier_i(Ts:Te), carrier_q(Ts:Te)
        real(kind=sp)    :: signal_i(Ts:Te), signal_q(Ts:Te)
        real(kind=sp)    :: complex_env_i(Ts:Te), complex_env_q(Ts:Te)
        complex(kind=sp) :: A0, Ac
        real(kind=sp)    :: invT, fc, dt_norm
        real(kind=sp)    :: E_sine, E_sinsq, E_trap
        real(kind=sp)    :: max_carrier_err, max_sig_err
        integer(kind=i4) :: ioerr, i__
        character(len=160) :: msg
        logical :: ok
        print*, header 
        code_seq = [1.0_sp,-1.0_sp,1.0_sp,-1.0_sp,1.0_sp,-1.0_sp,1.0_sp,-1.0_sp,1.0_sp,-1.0_sp,1.0_sp,-1.0_sp, &
                    1.0_sp,-1.0_sp,1.0_sp,-1.0_sp,1.0_sp,-1.0_sp,1.0_sp,-1.0_sp,1.0_sp,-1.0_sp,1.0_sp,-1.0_sp]
        A0          = cmplx(1.0_sp, 0.0_sp, kind=sp)
        Ac          = cmplx(1.0_sp, 0.0_sp, kind=sp)
        invT        = 1.0_sp
        fc          = 10.0_sp
        dt_norm     = 1.0_sp / real(Te - Ts + 1_i4, kind=sp)

        ! 1A. Half-Sine Pulse Energy
        call modulate_AM_broadband_signal_v1("Sine", baude_rate, Ns, Ne, Ts, Te, &
                                          A0, Ac, invT, fc, code_seq,         &
                                          carrier, complex_env, signal,       &
                                          samples, carrier_i, carrier_q,      &
                                          signal_i, signal_q,                 &
                                          complex_env_i, complex_env_q, ioerr)
#if 0
        print*, complex_env 
#endif 
        E_sine = sum(abs(complex_env)**2) * dt_norm
        max_carrier_err = maxval(abs(abs(carrier) - abs(Ac)))
        max_sig_err     = maxval(abs(signal - complex_env * carrier))
        ok = (ioerr == 0_i4) .and. (abs(E_sine - 0.5_sp) < tol) .and. &
             (max_carrier_err < 1.0e-5_sp) .and. (max_sig_err < 1.0e-5_sp)
        write(msg, '(A,F9.6,A,ES10.3)') "E_sine=", E_sine, " (expected 0.500000), |carrier|-1 err=", max_carrier_err
        call report_test("Envelope Energy & Unit Carrier: Half-Sine", ok, n_passed, n_failed, msg)

        ! 1B. Sine-Squared Pulse Energy
        call modulate_AM_broadband_signal_v1("Sine_squared", baude_rate, Ns, Ne, Ts, Te, &
                                          A0, Ac, invT, fc, code_seq,                 &
                                          carrier, complex_env, signal,               &
                                          samples, carrier_i, carrier_q,              &
                                          signal_i, signal_q,                         &
                                          complex_env_i, complex_env_q, ioerr)

        E_sinsq = sum(abs(complex_env)**2) * dt_norm
        ok = (ioerr == 0_i4) .and. (abs(E_sinsq - 0.375_sp) < tol)
        write(msg, '(A,F9.6,A)') "E_sinsq=", E_sinsq, " (expected 0.375000)"
        call report_test("Envelope Energy: Sine-Squared", ok, n_passed, n_failed, msg)

        ! 1C. Trapezoidal Pulse Energy (alpha = 0.25 -> 2/3)
        call modulate_AM_broadband_signal_v1("Trapezoidal", baude_rate, Ns, Ne, Ts, Te, &
                                          A0, Ac, invT, fc, code_seq,                &
                                          carrier, complex_env, signal,              &
                                          samples, carrier_i, carrier_q,             &
                                          signal_i, signal_q,                        &
                                          complex_env_i, complex_env_q, ioerr)

        E_trap = sum(abs(complex_env)**2) * dt_norm
        ok = (ioerr == 0_i4) .and. (abs(E_trap - (2.0_sp / 3.0_sp)) < tol)
        write(msg, '(A,F9.6,A)') "E_trap=", E_trap, " (expected 0.666667)"
        call report_test("Envelope Energy: Trapezoidal (alpha=0.25)", ok, n_passed, n_failed, msg)

        ! 1D. Real/Imag Split Consistency Check
        max_sig_err = 0.0_sp
        do i__ = Ts, Te
            max_sig_err = max(max_sig_err, abs(real(signal(i__)) - signal_i(i__)))
            max_sig_err = max(max_sig_err, abs(aimag(signal(i__)) - signal_q(i__)))
            max_sig_err = max(max_sig_err, abs(real(complex_env(i__)) - complex_env_i(i__)))
            max_sig_err = max(max_sig_err, abs(aimag(complex_env(i__)) - complex_env_q(i__)))
        end do
        ok = (max_sig_err < 1.0e-6_sp)
        write(msg, '(A,ES10.3)') "Max I/Q split mismatch = ", max_sig_err
        call report_test("In-Phase / Quadrature Array Split Consistency", ok, n_passed, n_failed, msg)
        print*, footer 
    end subroutine test_envelope_energy

    !---------------------------------------------------------------------------
    ! Test 2: Symbol Pulse Orthogonality & Non-Overlapping Support
    ! Verifies that across N_sym = 8 symbols:
    !   1) Distinct symbol waveforms samples(k1, :) and samples(k2, :) are
    !      strictly orthogonal: <s_k1, s_k2> = 0 for k1 /= k2.
    !   2) Superposition holds: sum_k samples(k, i) == complex_env(i).
    !   3) Total multi-symbol energy equals N_sym * E_single_symbol.
    !---------------------------------------------------------------------------
    subroutine test_pulse_orthogonality(n_passed, n_failed)
        integer(kind=i4), intent(inout) :: n_passed
        integer(kind=i4), intent(inout) :: n_failed

        integer(kind=i4), parameter :: baude_rate = 8_i4
        integer(kind=i4), parameter :: Ns = 1_i4, Ne = 8_i4
        integer(kind=i4), parameter :: Ts = 0_i4, Te = 8191_i4
        real(kind=sp),    parameter :: tol = 1.0e-4_sp
        character(len=64),parameter  :: header = "[TEST #2: pulse_orthogonality -- START]"
        character(len=64),parameter  :: footer = "[TEST #2: pulse_orthogonality -- END]"
        real(kind=sp)    :: code_seq(1:baude_rate)
        complex(kind=sp) :: carrier(Ts:Te), complex_env(Ts:Te), signal(Ts:Te)
        complex(kind=sp) :: samples(Ns:Ne, Ts:Te)
        real(kind=sp)    :: carrier_i(Ts:Te), carrier_q(Ts:Te)
        real(kind=sp)    :: signal_i(Ts:Te), signal_q(Ts:Te)
        real(kind=sp)    :: complex_env_i(Ts:Te), complex_env_q(Ts:Te)
        complex(kind=sp) :: A0, Ac, inner_prod
        real(kind=sp)    :: invT, fc, dt_norm
        real(kind=sp)    :: max_cross_corr, max_superpos_err, total_energy, expected_energy
        integer(kind=i4) :: ioerr, k1, k2, i__, e_idx
        character(len=16)  :: env_list(3)
        character(len=160) :: msg
        logical :: ok
        print*, header 
        code_seq = [1.0_sp, -1.0_sp, 1.0_sp, 1.0_sp, -1.0_sp, -1.0_sp, 1.0_sp, -1.0_sp]
        A0       = cmplx(2.0_sp, -1.0_sp, kind=sp) ! |A0|^2 = 5.0
        Ac       = cmplx(1.0_sp,  0.0_sp, kind=sp)
        invT     = 1.0_sp
        fc       = 16.0_sp
        dt_norm  = real(Ne - Ns + 1_i4, kind=sp) / real(Te - Ts + 1_i4, kind=sp)

        env_list(1) = "Trapezoidal"
        env_list(2) = "Sine_squared"
        env_list(3) = "Sine"

        do e_idx = 1, 3
            call modulate_AM_broadband_signal_v1(trim(env_list(e_idx)), baude_rate, Ns, Ne, Ts, Te, &
                                              A0, Ac, invT, fc, code_seq,                        &
                                              carrier, complex_env, signal,                      &
                                              samples, carrier_i, carrier_q,                     &
                                              signal_i, signal_q,                                &
                                              complex_env_i, complex_env_q, ioerr)

            max_cross_corr = 0.0_sp
            do k1 = Ns, Ne
                do k2 = Ns, Ne
                    if (k1 /= k2) then
                        inner_prod = dot_product(samples(k1, :), samples(k2, :)) * dt_norm
                        max_cross_corr = max(max_cross_corr, abs(inner_prod))
                    end if
                end do
            end do

            max_superpos_err = 0.0_sp
            do i__ = Ts, Te
                max_superpos_err = max(max_superpos_err, abs(sum(samples(Ns:Ne, i__)) - complex_env(i__)))
            end do

            total_energy = sum(abs(complex_env)**2) * dt_norm
            select case (e_idx)
                case (1)
                    expected_energy = real(Ne - Ns + 1_i4, kind=sp) * (abs(A0)**2) * (2.0_sp / 3.0_sp)
                case (2)
                    expected_energy = real(Ne - Ns + 1_i4, kind=sp) * (abs(A0)**2) * 0.375_sp
                case (3)
                    expected_energy = real(Ne - Ns + 1_i4, kind=sp) * (abs(A0)**2) * 0.5_sp
            end select

            ok = (ioerr == 0_i4) .and. (max_cross_corr < 1.0e-6_sp) .and. &
                 (max_superpos_err < 1.0e-5_sp) .and. (abs(total_energy - expected_energy) < 5.0e-3_sp)
            write(msg, '(A,A,ES9.2,A,F8.4,A,F8.4)') trim(env_list(e_idx)), &
                  ": max_cross=", max_cross_corr, ", E=", total_energy, "/", expected_energy
            !print*, "Envelope:",trim(env_list(e_idx)),"max_cross=", max_cross_corr, ", E=", total_energy, "/", expected_energy
            call report_test("Multi-Symbol Orthogonality & Superposition (" // trim(env_list(e_idx)) // ")", &
                             ok, n_passed, n_failed, msg)
        end do
        print*, footer 
    end subroutine test_pulse_orthogonality

    !---------------------------------------------------------------------------
    ! Test 3: Stochastic Perturbations & Stationarity (modulate_add_noise_AM_broadband_signal)
    ! Verifies:
    !   1) Zero-noise limit (scale_r = scale_i = 0) matches deterministic envelope energy.
    !   2) Non-zero additive noise produces bounded, non-drifting stationary perturbations
    !      (first-half variance vs second-half variance remain comparable — no random walk).
    !   3) All four clamped noise distributions execute cleanly across all envelopes.
    !---------------------------------------------------------------------------
    subroutine test_noisy_perturbations(n_passed, n_failed)
        integer(kind=i4), intent(inout) :: n_passed
        integer(kind=i4), intent(inout) :: n_failed

        integer(kind=i4), parameter :: baude_rate = 4_i4
        integer(kind=i4), parameter :: Ns = 1_i4, Ne = 4_i4
        integer(kind=i4), parameter :: Ts = 0_i4, Te = 4095_i4
        integer(kind=i4), parameter :: Tmid = (Ts + Te) / 2_i4
        character(len=64),parameter  :: header = "[TEST #3: noise_perturbation -- START]"
        character(len=64),parameter  :: footer = "[TEST #3: noise_perturbation -- END]"
        real(kind=sp)    :: code_seq(1:baude_rate)
        complex(kind=sp) :: carrier(Ts:Te), complex_env(Ts:Te), signal(Ts:Te)
        complex(kind=sp) :: samples(Ns:Ne, Ts:Te)
        real(kind=sp)    :: carrier_i(Ts:Te), carrier_q(Ts:Te)
        real(kind=sp)    :: signal_i(Ts:Te), signal_q(Ts:Te)
        real(kind=sp)    :: complex_env_i(Ts:Te), complex_env_q(Ts:Te)
        type(rand_distro_params_t) :: rd_params
        complex(kind=sp) :: A0, Ac, Ac_orig
        real(kind=sp)    :: invT, fc, dt_norm
        real(kind=sp)    :: E_zero_noise, E_expected
        real(kind=sp)    :: rms_err_first_half, rms_err_second_half, drift_ratio
        integer(kind=i4) :: ioerr, d_idx
        character(len=32)  :: distros(4)
        character(len=160) :: msg
        logical :: ok
        print*, header 
        code_seq = [1.0_sp, 1.0_sp, 1.0_sp, 1.0_sp]
        A0       = cmplx(1.0_sp, 0.0_sp, kind=sp)
        Ac_orig  = cmplx(1.0_sp, 0.0_sp, kind=sp)
        invT     = 1.0_sp
        fc       = 12.0_sp
        dt_norm  = real(Ne - Ns + 1_i4, kind=sp) / real(Te - Ts + 1_i4, kind=sp)

        rd_params%random_weibull_a_r = 1.5_sp
        rd_params%random_weibull_a_i = 1.5_sp
        rd_params%random_beta_aa_r   = 2.0_sp
        rd_params%random_beta_bb_r   = 5.0_sp
        rd_params%random_beta_aa_i   = 2.0_sp
        rd_params%random_beta_bb_i   = 5.0_sp
        rd_params%random_beta_first  = .true.

        ! 3A. Zero-Noise Limit Check
        Ac = Ac_orig
        call modulate_add_noise_AM_broadband_signal_v1("Sine", baude_rate, Ns, Ne, Ts, Te, &
                                                    A0, Ac, invT, fc, 0.0_sp, 0.0_sp,   &
                                                    rd_params, "random_normal",         &
                                                    code_seq, carrier, complex_env,     &
                                                    signal, samples,                    &
                                                    carrier_i, carrier_q,               &
                                                    signal_i, signal_q,                 &
                                                    complex_env_i, complex_env_q, ioerr)

        E_zero_noise = sum(abs(complex_env)**2) * dt_norm
        E_expected   = 4.0_sp * 0.5_sp
        ok = (ioerr == 0_i4) .and. (abs(E_zero_noise - E_expected) < 1.0e-3_sp) .and. &
             (abs(Ac - Ac_orig) < 1.0e-6_sp)
        write(msg, '(A,F8.5,A,F8.5)') "Zero-noise energy=", E_zero_noise, " vs expected=", E_expected
        call report_test("Noisy Modulator: Zero-Noise Limit & Nominal Ac Preservation", ok, n_passed, n_failed, msg)

        ! 3B. Stationarity (No Random-Walk Drift) across all 4 distributions
        distros(1) = "random_normal"
        distros(2) = "rand_exponential_clamped"
        distros(3) = "rand_weibull_clamped"
        distros(4) = "rand_beta_clamped"

        do d_idx = 1, 4
            Ac = Ac_orig
            call modulate_add_noise_AM_broadband_signal_v1("Trapezoidal", baude_rate, Ns, Ne, Ts, Te, &
                                                        A0, Ac, invT, fc, 0.05_sp, 0.05_sp,       &
                                                        rd_params, trim(distros(d_idx)),          &
                                                        code_seq, carrier, complex_env,           &
                                                        signal, samples,                          &
                                                        carrier_i, carrier_q,                     &
                                                        signal_i, signal_q,                       &
                                                        complex_env_i, complex_env_q, ioerr)

            rms_err_first_half  = sqrt(sum(abs(abs(carrier(Ts:Tmid)) - 1.0_sp)**2) / real(Tmid - Ts + 1_i4, kind=sp))
            rms_err_second_half = sqrt(sum(abs(abs(carrier(Tmid+1:Te)) - 1.0_sp)**2) / real(Te - Tmid, kind=sp))
            drift_ratio         = rms_err_second_half / max(1.0e-7_sp, rms_err_first_half)

            ! Stationary perturbation should have comparable RMS error in both halves (ratio ~ 1.0, < 2.0)
            ok = (ioerr == 0_i4) .and. (rms_err_first_half > 0.0_sp) .and. &
                 (drift_ratio > 0.5_sp) .and. (drift_ratio < 2.0_sp)
            write(msg, '(A,A,ES9.2,A,ES9.2,A,F5.2)') trim(distros(d_idx)), &
                  ": RMS_1st=", rms_err_first_half, ", RMS_2nd=", rms_err_second_half, ", ratio=", drift_ratio
            call report_test("Stationary Noise Perturbation (" // trim(distros(d_idx)) // ")", &
                             ok, n_passed, n_failed, msg)
        end do
        print*, footer 
    end subroutine test_noisy_perturbations

    !---------------------------------------------------------------------------
    ! Test 4: Defensive Error Code Handling
    !---------------------------------------------------------------------------
    subroutine test_error_handling(n_passed, n_failed)
        integer(kind=i4), intent(inout) :: n_passed
        integer(kind=i4), intent(inout) :: n_failed
        character(len=64),parameter  :: header = "[TEST #4: error_handling -- START]"
        character(len=64),parameter  :: footer = "[TEST #4: error_handling -- END]"
        integer(kind=i4), parameter :: baude_rate = 4_i4
        integer(kind=i4), parameter :: Ts = 0_i4, Te = 63_i4
        real(kind=sp)    :: code_seq(1:baude_rate)
        complex(kind=sp) :: carrier(Ts:Te), complex_env(Ts:Te), signal(Ts:Te)
        complex(kind=sp) :: samples(1:4, Ts:Te)
        real(kind=sp)    :: carrier_i(Ts:Te), carrier_q(Ts:Te)
        real(kind=sp)    :: signal_i(Ts:Te), signal_q(Ts:Te)
        real(kind=sp)    :: complex_env_i(Ts:Te), complex_env_q(Ts:Te)
        type(rand_distro_params_t) :: rd_params
        complex(kind=sp) :: A0, Ac
        integer(kind=i4) :: ioerr
        print*, header 
        code_seq = 1.0_sp
        A0 = cmplx(1.0_sp, 0.0_sp, kind=sp)
        Ac = cmplx(1.0_sp, 0.0_sp, kind=sp)

        ! Invalid envelope_type -> ioerr = -1
        call modulate_AM_broadband_signal_v1("Gaussian_Invalid", baude_rate, 1_i4, 4_i4, Ts, Te, &
                                          A0, Ac, 1.0_sp, 5.0_sp, code_seq,                   &
                                          carrier, complex_env, signal, samples,              &
                                          carrier_i, carrier_q, signal_i, signal_q,           &
                                          complex_env_i, complex_env_q, ioerr)
        call report_test("Error Handling: Invalid envelope_type (ioerr == -1)", &
                         (ioerr == -1_i4), n_passed, n_failed)

        ! Out-of-bounds Ne > baude_rate -> ioerr = -2
        call modulate_AM_broadband_signal_v1("Sine", baude_rate, 1_i4, 8_i4, Ts, Te,   &
                                          A0, Ac, 1.0_sp, 5.0_sp, code_seq,         &
                                          carrier, complex_env, signal, samples,    &
                                          carrier_i, carrier_q, signal_i, signal_q, &
                                          complex_env_i, complex_env_q, ioerr)
        call report_test("Error Handling: Symbol index bounds Ne > baude_rate (ioerr == -2)", &
                         (ioerr == -2_i4), n_passed, n_failed)

        ! Invalid time window Ts > Te -> ioerr = -3
        call modulate_AM_broadband_signal_v1("Sine", baude_rate, 1_i4, 4_i4, 10_i4, 5_i4, &
                                          A0, Ac, 1.0_sp, 5.0_sp, code_seq,            &
                                          carrier, complex_env, signal, samples,       &
                                          carrier_i, carrier_q, signal_i, signal_q,    &
                                          complex_env_i, complex_env_q, ioerr)
        call report_test("Error Handling: Invalid sample window Ts > Te (ioerr == -3)", &
                         (ioerr == -3_i4), n_passed, n_failed)

        ! Invalid noise distribution -> ioerr = -4
        call modulate_add_noise_AM_broadband_signal_v1("Sine", baude_rate, 1_i4, 4_i4, Ts, Te, &
                                                    A0, Ac, 1.0_sp, 5.0_sp, 0.1_sp, 0.1_sp, &
                                                    rd_params, "unknown_distro",            &
                                                    code_seq, carrier, complex_env,         &
                                                    signal, samples, carrier_i, carrier_q,  &
                                                    signal_i, signal_q,                     &
                                                    complex_env_i, complex_env_q, ioerr)
        call report_test("Error Handling: Invalid which_distro (ioerr == -4)", &
                         (ioerr == -4_i4), n_passed, n_failed)
        print*, footer 
    end subroutine test_error_handling

    !---------------------------------------------------------------------------
    ! Master Test Runner
    !---------------------------------------------------------------------------
    subroutine run_all_AM_broadband_tests(n_passed, n_failed)
        integer(kind=i4), intent(out) :: n_passed
        integer(kind=i4), intent(out) :: n_failed

        n_passed = 0_i4
        n_failed = 0_i4

        write(*, '(A)') "======================================================================"
        write(*, '(A)') " Functional Test Suite: mod_AM_broadband_signal (Makarov & Tsikin)"
        write(*, '(A)') "======================================================================"

        call test_envelope_energy(n_passed, n_failed)
        call test_pulse_orthogonality(n_passed, n_failed)
        call test_noisy_perturbations(n_passed, n_failed)
        call test_error_handling(n_passed, n_failed)

        write(*, '(A)') "======================================================================"
        write(*, '(A,I0,A,I0,A)') " Summary: ", n_passed, " passed, ", n_failed, " failed."
        write(*, '(A)') "======================================================================"
    end subroutine run_all_AM_broadband_tests

end module mod_test_AM_broadband_signal_v1

program main
    use mod_kinds, only : i4
    use mod_test_AM_broadband_signal_v1, only : run_all_AM_broadband_tests
    implicit none

    integer(kind=i4) :: passed_count
    integer(kind=i4) :: failed_count

    passed_count = 0_i4
    failed_count = 0_i4

    call run_all_AM_broadband_tests(passed_count, failed_count)

    print *, "====================================================================="
    print '(A,I4,A,I4)', " AM Broadband Signal Suite Finished -> Passed: ", &
                         passed_count, " | Failed: ", failed_count
    print *, "====================================================================="

    if (failed_count > 0_i4) then
        error stop 1
    end if
end program main
