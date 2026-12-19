module physics_routine
  use reaction_scattering
  use reaction_pair_production
  use reaction_photo_ionization
  implicit none

contains

  function select_reaction(energy, pr) result(id)
    real(kind(1.d0)), intent(in) :: energy
    type(cross_section_probability), intent(inout) :: pr
    integer :: i_left, i_middle, id, i
    type(probability_distribution) :: pdf_left, pdf_right
    real(kind(1.d0)), allocatable :: probabilities_left(:), probabilities_right(:)
    real(kind(1.d0)) :: y_left, x_left, y_middle, x_middle, x_value
    real(kind(1.d0)) :: random_value, value1
    id=502
    i_left=int(energy/pr%delta_energy)
    i_middle=i_left+1

    pdf_left=pr%pdf(i_left)
    probabilities_left=pdf_left%pdf
    pdf_right=pr%pdf(i_middle)
    probabilities_right=pdf_right%pdf

    x_left=i_left*pr%delta_energy
    x_middle=i_middle*pr%delta_energy
    x_value=energy
    random_value=std_uniform_distribution()

    do i=1, size(probabilities_left)
       y_left=probabilities_left(i)
       y_middle=probabilities_right(i)
       value1=interpolation_function(x_left, x_middle, y_left,  y_middle, x_value)

       if(random_value<value1) then
          id=pdf_left%reaction_ids(i)
          exit
       end if
    end do

  end function select_reaction

  function reaction_function(endf, ph, mfp, energy_lost, pr) result(end)
    type(tape), intent(inout) :: endf
    type(photon), pointer, intent(inout) :: ph
    type(coordinate), intent(in) :: mfp
    real(kind(1.d0)), intent(inout) :: energy_lost
    type(cross_section_probability), intent(inout) :: pr
    real(kind(1.d0)) :: energy_before
    integer :: reaction_id
    logical :: end
    end=.false.
    reaction_id=select_reaction(ph%energy, pr)

    select case (reaction_id)
    case(502)
       call coherent_scattering_reaction(ph, endf)
       energy_lost=0.0_8 ! No energy is lost in coherent/elastic scattering.
    case(504)
       energy_before=ph%energy
       call incoherent_scattering_reaction(ph, endf)
       energy_lost=energy_before-ph%energy
    case(515)
       energy_lost=ph%energy-energy_threshold_pair_elec
       call pair_production(ph, mfp)
    case(517)
       energy_lost=ph%energy-energy_threshold_pair_nuc
       call pair_production(ph, mfp)
    case default
       energy_before=ph%energy
       end=photo_ionization(ph, endf, reaction_id)
       energy_lost=energy_before-ph%energy
    end select

  end function reaction_function

end module physics_routine
