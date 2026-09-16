module photon_type
  use constants, only: pi, pi2, meters_per_centimeter
  use coordinate_type
  use cross_section_pdf
  implicit none

  type :: photon
     integer :: id
     real(kind(1.d0)) :: energy
     type(coordinate) :: direction
     type(coordinate) :: origin
     type(coordinate) :: mfp
     type(photon), pointer :: next_photon => null()
     type(photon), pointer :: previous_photon => null()
  end type photon

contains

  subroutine random_emission_direction(this)
    ! Create an unit vector pointing in random direction
    ! using spherical coordinates. The radius of the sphere
    ! is not sampled because the sampling is done from the
    ! origin of the sphere.
    type(photon), intent(inout) :: this
    type(coordinate) :: random_emission_direction1
    real(kind(1.d0)) :: azimuthal_angle, polar_angle

    azimuthal_angle=pi2*std_uniform_distribution()
    polar_angle=pi*std_uniform_distribution()
    random_emission_direction1%x=sin(polar_angle)*cos(azimuthal_angle)
    random_emission_direction1%y=sin(polar_angle)*sin(azimuthal_angle)
    random_emission_direction1%z=cos(polar_angle)
    this%direction=random_emission_direction1
  end subroutine random_emission_direction

  function calculate_mfp(this, mu, density) result(mfp)
    type(photon), intent(inout) :: this
    real(kind(1.d0)), intent(in) :: mu, density
    type(coordinate) :: mfp
    mfp=this%origin+mu*this%direction*log(rng(0.0_8, 1.0_8))
  end function calculate_mfp

  subroutine create_photon(this, energy, origin)
    real(kind(1.d0)), intent(inout) :: energy
    type(coordinate), intent(inout) :: origin
    type(photon), intent(inout):: this
    this%origin=origin
    this%energy=energy
    call random_emission_direction(this)
  end subroutine create_photon

  ! function reaction_function1(endf, ph, mfp, energy_lost, pdf) result(end)
  !   type(cross_section_probability), intent(inout) :: pdf
  !   type(tape), intent(inout) :: endf
  !   type(photon), pointer, intent(inout) :: ph
  !   type(coordinate), intent(in) :: mfp
  !   real(kind(1.d0)), intent(inout) :: energy_lost
  !   real(kind(1.d0)) :: energy_before
  !   integer :: reaction_id
  !   logical :: end
  !   end=.false.
  !   ! reaction_id=select_reaction(endf, ph%energy)
  !   reaction_id=get_reaction(ph%energy, pdf)

  !   select case (reaction_id)
  !   case(502)
  !      call coherent_scattering_reaction(ph, endf)
  !      energy_lost=0.0_8 ! No energy is lost in coherent/elastic scattering.
  !   case(504)
  !      energy_before=ph%energy
  !      call incoherent_scattering_reaction(ph, endf)
  !      energy_lost=energy_before-ph%energy
  !   case(515)
  !      energy_lost=ph%energy-energy_threshold_pair_elec
  !      call pair_production(ph, mfp)
  !   case(517)
  !      energy_lost=ph%energy-energy_threshold_pair_nuc
  !      call pair_production(ph, mfp)
  !   case default
  !      energy_before=ph%energy
  !      end=photo_ionization(ph, endf, reaction_id)
  !      energy_lost=energy_before-ph%energy
  !   end select

  ! end function reaction_function1

end module photon_type
