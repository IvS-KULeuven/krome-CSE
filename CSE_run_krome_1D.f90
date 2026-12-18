program main
    use, intrinsic :: iso_fortran_env, only: real64
    use, intrinsic :: ieee_arithmetic, only: ieee_is_finite
    use krome_main
    use krome_user
    implicit none

    character(len=500) :: output_file, parent_file, input_file, profile_file
    character(len=500) :: directory, model_name, message, key, value, species_file
    character(len=2000) :: line
    character(len=16) :: species_names(krome_nmols)
    integer :: i, substep, input_unit, parent_unit, profile_unit, output_unit, io_status
    integer :: separator, basename_start, row_count
    integer :: nsubsteps = 10
    real(real64) :: sub_timestep, abundance(krome_nmols), temperature
    real(real64) :: fraction, radial_fraction, sub_radius, sub_previous_radius, sub_density, sub_auv, sub_xi
    real(real64) :: albedo, auv_av, zeta, velocity, physical(5), next_physical(5)
    real(real64) :: r_star, t_star, r_dust, t_bin, r_bin, dust_radius, auv_dust
    real(real64) :: g_star, g_comp, delta_auv
    logical :: have_velocity, oxygen_rich, stellar_photons, companion_photons

    call get_command_argument(1, input_file, status=io_status)
    input_file = trim(input_file)
    if (io_status /= 0 .or. input_file == '') then
        error stop 'Usage: run_CSE_krome_1D models/inputChemistry_model_*.txt [parent_abundances [output_file]]'
    end if

    basename_start = scan(trim(input_file), '/', back=.true.) + 1
    model_name = input_file(basename_start:)
    if (index(trim(model_name), 'inputChemistry_') /= 1) error stop 'Expected an inputChemistry_model_*.txt file'
    model_name = model_name(len('inputChemistry_') + 1:)
    separator = len_trim(model_name)
    if (separator <= 4) error stop 'Missing model name in input filename'
    if (model_name(separator - 3:separator) /= '.txt') error stop 'Expected a .txt input file'
    model_name = model_name(:separator - 4)
    directory = input_file(:basename_start - 1)//trim(model_name)//'/'
    profile_file = trim(directory)//'csphyspar_smooth.out'
    output_file = trim(directory)//'csfrac_krome.out'
    if (command_argument_count() >= 2) then
        call get_command_argument(2, parent_file, status=io_status)
        if (io_status /= 0) error stop 'Cannot read parent abundance filename'
    else
        parent_file = ''
    end if
    if (command_argument_count() >= 3) then
        call get_command_argument(3, output_file, status=io_status)
        if (io_status /= 0) error stop 'Cannot read output filename'
    end if
    if (trim(output_file) == trim(profile_file) .or. trim(output_file) == trim(input_file) .or. &
        trim(output_file) == trim(parent_file)) error stop 'Output must not overwrite an input file'

    albedo = 0.5_real64
    auv_av = 4.65_real64
    zeta = 1.0_real64
    r_star = 0.0_real64
    t_star = 0.0_real64
    r_dust = 0.0_real64
    t_bin = 0.0_real64
    r_bin = 0.0_real64
    stellar_photons = .false.
    companion_photons = .false.
    have_velocity = .false.
    species_file = ''
    open (newunit=input_unit, file=input_file, status='old', action='read', &
        iostat=io_status, iomsg=message)
    if (io_status /= 0) error stop trim(message)
    do
        read (input_unit, '(a)', iostat=io_status, iomsg=message) line
        if (is_iostat_end(io_status)) exit
        if (io_status /= 0) error stop trim(message)
        separator = index(line, '!')
        if (separator > 0) line = line(:separator - 1)
        separator = index(line, '=')
        if (separator == 0) cycle
        key = trim(adjustl(line(:separator - 1)))
        value = adjustl(line(separator + 1:))
        select case (trim(key))
        case ('VELOCITY')
            read (value, *, iostat=io_status, iomsg=message) velocity
            have_velocity = .true.
        case ('ALBEDO')
            read (value, *, iostat=io_status, iomsg=message) albedo
        case ('AUV_AV')
            read (value, *, iostat=io_status, iomsg=message) auv_av
        case ('ZETA')
            read (value, *, iostat=io_status, iomsg=message) zeta
        case ('ISTELLAR')
            read (value, *, iostat=io_status, iomsg=message) i
            if (io_status == 0) then
                if (i /= 0 .and. i /= 1) error stop 'ISTELLAR must be 0 or 1'
                stellar_photons = i == 1
            end if
        case ('IBIN')
            read (value, *, iostat=io_status, iomsg=message) i
            if (io_status == 0) then
                if (i /= 0 .and. i /= 1) error stop 'IBIN must be 0 or 1'
                companion_photons = i == 1
            end if
        case ('R_STAR')
            read (value, *, iostat=io_status, iomsg=message) r_star
        case ('T_STAR')
            read (value, *, iostat=io_status, iomsg=message) t_star
        case ('RDUST')
            read (value, *, iostat=io_status, iomsg=message) r_dust
        case ('TBIN')
            read (value, *, iostat=io_status, iomsg=message) t_bin
        case ('RBIN')
            read (value, *, iostat=io_status, iomsg=message) r_bin
        case ('SPECIES_FILE')
            species_file = trim(value)
        case default
            cycle
        end select
        if (io_status /= 0) error stop trim(message)
    end do
    close (input_unit)
    if (.not. have_velocity) error stop 'VELOCITY is required in the chemistry input'
    if (.not. ieee_is_finite(velocity) .or. velocity <= 0) error stop 'VELOCITY must be positive and finite'
    if (.not. ieee_is_finite(albedo) .or. albedo < 0 .or. albedo >= 1) error stop 'ALBEDO must be in [0, 1)'
    if (.not. ieee_is_finite(auv_av) .or. auv_av <= 0) error stop 'AUV_AV must be positive and finite'
    if (stellar_photons .or. companion_photons) then
        if (.not. ieee_is_finite(r_star) .or. r_star <= 0) error stop 'R_STAR must be positive and finite for internal photons'
        if (.not. ieee_is_finite(r_dust) .or. r_dust <= 0) error stop 'RDUST must be positive and finite for internal photons'
        dust_radius = r_dust * r_star
        if (.not. ieee_is_finite(dust_radius)) error stop 'RDUST * R_STAR must be finite'
        if (stellar_photons) then
            if (.not. ieee_is_finite(t_star) .or. t_star <= 0) error stop 'T_STAR must be positive and finite when ISTELLAR=1'
            g_star = blackbody_uv_field(t_star, 50.0_real64)
            if (.not. ieee_is_finite(g_star)) error stop 'Cannot calculate the stellar UV field'
        end if
        if (companion_photons) then
            if (t_bin /= 4000.0_real64 .and. t_bin /= 6000.0_real64 .and. t_bin /= 10000.0_real64) then
                error stop 'TBIN must be 4000, 6000, or 10000 K when IBIN=1'
            end if
            if (.not. ieee_is_finite(r_bin) .or. r_bin <= 0) error stop 'RBIN must be positive and finite when IBIN=1'
            g_comp = blackbody_uv_field(t_bin, 50.0_real64 * r_star / r_bin)
            if (.not. ieee_is_finite(g_comp)) error stop 'Cannot calculate the companion UV field'
        end if
    end if
    oxygen_rich = index(trim(species_file), '_O') > 0

    call krome_init()
    if (stellar_photons) call krome_set_user_Gstar(g_star)
    if (companion_photons) then
        call krome_set_user_Gcomp(g_comp)
        call krome_set_user_rbinscale((r_bin / r_star)**2)
    end if
    call krome_set_user_alb(albedo)
    call krome_set_user_AuvAv(auv_av)
    call krome_set_user_V(velocity)
    call krome_set_user_zeta(zeta)
    abundance = 0.0_real64
    if (parent_file /= '') then
        open (newunit=parent_unit, file=parent_file, status='old', action='read', &
            iostat=io_status, iomsg=message)
        if (io_status /= 0) error stop trim(message)
        do i = 1, krome_nmols
            read (parent_unit, *, iostat=io_status, iomsg=message) abundance(i)
            if (io_status /= 0) error stop trim(message)
        end do
        close (parent_unit)
    else
        abundance(KROME_idx_H2) = 0.5_real64
        abundance(KROME_idx_He) = 8.5e-2_real64
        abundance(KROME_idx_N2) = 2e-5_real64
        if (oxygen_rich) then
            abundance(KROME_idx_CO) = 1.5e-4_real64
            abundance(KROME_idx_H2O) = 1.075e-4_real64
            abundance(KROME_idx_SiO) = 1.355e-5_real64
            abundance(KROME_idx_H2S) = 8.75e-6_real64
            abundance(KROME_idx_SO2) = 1.86e-6_real64
            abundance(KROME_idx_SO) = 1.53e-6_real64
            abundance(KROME_idx_SiS) = 4.765e-7_real64
            abundance(KROME_idx_NH3) = 3.125e-7_real64
            abundance(KROME_idx_CO2) = 1.5e-7_real64
            abundance(KROME_idx_HCN) = 1.295e-7_real64
            abundance(KROME_idx_PO) = 3.875e-8_real64
            abundance(KROME_idx_CS) = 2.785e-8_real64
            abundance(KROME_idx_PN) = 7.5e-9_real64
            abundance(KROME_idx_F) = 5e-9_real64
            abundance(KROME_idx_Cl) = 5e-9_real64
        else
            abundance(KROME_idx_CO) = 4e-4_real64
            abundance(KROME_idx_C2H2) = 2.19e-5_real64
            abundance(KROME_idx_HCN) = 2.045e-5_real64
            abundance(KROME_idx_SiC2) = 9.35e-6_real64
            abundance(KROME_idx_CS) = 5.3e-6_real64
            abundance(KROME_idx_SiS) = 2.99e-6_real64
            abundance(KROME_idx_SiO) = 2.51e-6_real64
            abundance(KROME_idx_CH4) = 1.75e-6_real64
            abundance(KROME_idx_H2O) = 1.275e-6_real64
            abundance(KROME_idx_HCl) = 1.625e-7_real64
            abundance(KROME_idx_C2H4) = 3.425e-8_real64
            abundance(KROME_idx_NH3) = 3e-8_real64
            abundance(KROME_idx_HCP) = 1.25e-8_real64
            abundance(KROME_idx_HF) = 8.5e-9_real64
            abundance(KROME_idx_H2S) = 2e-9_real64
        end if
        abundance(KROME_idx_e) = krome_get_electrons(abundance)
    end if
    if (.not. all(ieee_is_finite(abundance)) .or. any(abundance < 0)) then
        error stop 'Initial abundances must be nonnegative and finite'
    end if

    open (newunit=profile_unit, file=profile_file, status='old', action='read', &
        iostat=io_status, iomsg=message)
    if (io_status /= 0) error stop trim(message)
    do i = 1, 4
        read (profile_unit, '(a)', iostat=io_status, iomsg=message) line
        if (io_status /= 0) error stop trim(message)
    end do
    call read_physical(physical)
    if (is_iostat_end(io_status)) error stop 'Physical profile has no data rows'
    if (stellar_photons .or. companion_photons) then
        if (dust_radius >= physical(1)) error stop 'R_INNER_CHEM must be greater than RDUST * R_STAR'
        if (is_iostat_end(io_status)) error stop 'Internal photons require at least two physical profile rows'
        auv_dust = physical(4) * physical(1) / dust_radius
        if (.not. ieee_is_finite(auv_dust)) error stop 'Cannot determine AUV at RDUST'
    end if
    open (newunit=output_unit, file=output_file, status='replace', action='write', &
        iostat=io_status, iomsg=message)
    if (io_status /= 0) error stop trim(message)
    species_names = krome_get_names()
    write (output_unit, '(a)', advance='no') '# radius_cm'
    do i = 1, krome_nmols
        write (output_unit, '(1x,a)', advance='no') trim(species_names(i))
    end do
    write (output_unit, *)
    write (output_unit, '(*(es24.16e3,1x))') physical(1), abundance
    row_count = 1
    write (*, '(a)') 'Physical profile: '//trim(profile_file)
    do
        call read_physical(next_physical)
        if (is_iostat_end(io_status)) exit
        if (next_physical(1) <= physical(1)) error stop 'Profile radii must be strictly increasing'
        sub_previous_radius = physical(1)
        do substep = 1, nsubsteps
            fraction = real(substep, real64) / real(nsubsteps, real64)
            sub_radius = exp(log(physical(1)) + fraction * (log(next_physical(1)) - log(physical(1))))
            if (substep == nsubsteps) sub_radius = next_physical(1)
            sub_timestep = (sub_radius - sub_previous_radius) / velocity
            radial_fraction = (sub_radius - physical(1)) / (next_physical(1) - physical(1))
            sub_density = physical(2) + radial_fraction * (next_physical(2) - physical(2))
            temperature = physical(3) + radial_fraction * (next_physical(3) - physical(3))
            sub_auv = physical(4) * physical(1) / sub_radius
            sub_xi = physical(5) + radial_fraction * (next_physical(5) - physical(5))
            call krome_set_user_Auv(sub_auv)
            call krome_set_user_xi(sub_xi)
            if (stellar_photons .or. companion_photons) then
                delta_auv = auv_dust - sub_auv
                if (delta_auv < 0) error stop 'AUV must not increase outward from RDUST'
                call krome_set_user_rscale((50.0_real64 * r_star / sub_radius)**2)
                if (stellar_photons) call krome_set_user_Auv_star(delta_auv)
                if (companion_photons) call krome_set_user_Auv_comp(delta_auv)
            end if
            abundance = abundance * sub_density
            call krome(abundance, temperature, sub_timestep)
            abundance = abundance / sub_density
            sub_previous_radius = sub_radius
        end do
        write (output_unit, '(*(es24.16e3,1x))', iostat=io_status, iomsg=message) next_physical(1), abundance
        if (io_status /= 0) error stop trim(message)
        physical = next_physical
        row_count = row_count + 1
        ! nsubsteps = nsubsteps - 10
        ! if (nsubsteps < 1) nsubsteps = 1
        print*, "Radius: ", physical(1), " cm", " Row: ", row_count, " Substeps: ", nsubsteps
    end do
    close (profile_unit)
    close (output_unit)
    write (*, '(a,i0,a)') 'Wrote ', row_count, ' radial abundance rows to '//trim(output_file)

contains

    subroutine read_physical(values)
        real(real64), intent(out) :: values(5)

        do
            read (profile_unit, '(a)', iostat=io_status, iomsg=message) line
            if (is_iostat_end(io_status)) return
            if (io_status /= 0) error stop trim(message)
            if (len_trim(line) > 0) exit
        end do
        read (line, *, iostat=io_status, iomsg=message) values
        if (io_status /= 0) error stop trim(message)
        if (.not. all(ieee_is_finite(values))) error stop 'Physical profile contains nonfinite values'
        if (any(values(:3) <= 0)) error stop 'Radius, density, and temperature must be positive'
        if (any(values(4:) < 0)) error stop 'Extinction and radiation must be nonnegative'
    end subroutine read_physical

    pure real(real64) function blackbody_uv_field(temperature_value, radius_stellar) result(field)
        real(real64), intent(in) :: temperature_value, radius_stellar
        real(real64), parameter :: c = 2.9979e10_real64
        real(real64), parameter :: planck = 6.6261e-34_real64
        real(real64), parameter :: boltzmann = 1.3807e-23_real64
        real(real64), parameter :: pi = 3.14159_real64
        real(real64) :: x1, x2, sum1, sum2, n, draine_short, draine_long
        integer :: term

        x1 = 100.0_real64 * planck * (c / 100.0_real64) * (1.0e8_real64 / 912.0_real64) / &
            (boltzmann * temperature_value)
        x2 = 100.0_real64 * planck * (c / 100.0_real64) * (1.0e8_real64 / 2050.0_real64) / &
            (boltzmann * temperature_value)
        sum1 = 0.0_real64
        sum2 = 0.0_real64
        do term = 1, 5
            n = real(term, real64)
            sum1 = sum1 + (x1*x1/n + 2.0_real64*x1/(n*n) + 2.0_real64/(n*n*n)) * exp(-n*x1)
            sum2 = sum2 + (x2*x2/n + 2.0_real64*x2/(n*n) + 2.0_real64/(n*n*n)) * exp(-n*x2)
        end do
        draine_short = (-0.5_real64 * 3.2028e15_real64 / 2000.0_real64**2 + &
            (5.1542e18_real64 / 3.0_real64) / 2000.0_real64**3 - &
            0.25_real64 * 2.0546e21_real64 / 2000.0_real64**4) - &
            (-0.5_real64 * 3.2028e15_real64 / 912.0_real64**2 + &
            (5.1542e18_real64 / 3.0_real64) / 912.0_real64**3 - &
            0.25_real64 * 2.0546e21_real64 / 912.0_real64**4)
        draine_long = (732.0_real64 / 1.7_real64) * (2050.0_real64**1.7_real64 - 2000.0_real64**1.7_real64)
        field = (sum2 - sum1) * 2.0_real64 * (c / 100.0_real64) * &
            (boltzmann * temperature_value / (planck * (c / 100.0_real64)))**3 * &
            1.0e-4_real64 * pi / radius_stellar**2 / (draine_short + draine_long)
    end function blackbody_uv_field
end program main
