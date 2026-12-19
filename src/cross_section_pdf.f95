module cross_section_pdf
  use tape_type
  use search
  use random
  use constants, only:energy_threshold_pair_nuc, energy_threshold_pair_elec, cut_off_energy
  implicit none

  type :: probability_distribution
     real(kind(1.d0)), allocatable :: pdf(:)
     integer, allocatable :: reaction_ids(:)
  end type probability_distribution

  type :: cross_section_probability
     type(probability_distribution), allocatable :: pdf(:)
     real(kind(1.d0)), allocatable :: energy_range(:)
     real(kind(1.d0)) :: delta_energy
  end type cross_section_probability

contains

  function get_probabilities(pdf, i_left, i_middle, energy) result(id)
    type(cross_section_probability), intent(inout) :: pdf
    real(kind(1.d0)), intent(in) :: energy
    integer, intent(in) :: i_left, i_middle
    type(probability_distribution) :: pdf_left, pdf_right
    real(kind(1.d0)), allocatable :: probabilities_left(:), probabilities_right(:)
    real(kind(1.d0)) :: y_left, x_left, y_middle, x_middle, x_value
    real(kind(1.d0)) :: random_value, value1
    integer :: i, id, size1
    id=0
    pdf_left=pdf%pdf(i_left)
    probabilities_left=pdf_left%pdf
    pdf_right=pdf%pdf(i_middle)
    probabilities_right=pdf_right%pdf
    random_value=std_uniform_distribution()
    size1=size(probabilities_left)

    x_left=i_left*pdf%delta_energy
    x_middle=i_middle*pdf%delta_energy
    x_value=energy
    ! print *, size(probabilities_left), size(probabilities_right)
    ! print *, probabilities_left
    ! print *, probabilities_right

    do i=1, size1
       y_left=probabilities_left(i)
       y_middle=probabilities_right(i)
       ! value1=interpolation_function(x_left, x_middle, y_left,  y_middle, x_value)
       value1=0.5*(probabilities_left(i)+probabilities_right(i))
       ! print *, value1, random_value
       if(random_value<value1) then
          id=pdf_left%reaction_ids(i)
          exit
       end if
    end do
    ! print *, id
  end function get_probabilities

  function get_reaction(energy, pdf) result(id)
    real(kind(1.d0)), intent(in) :: energy
    type(cross_section_probability), intent(inout) :: pdf
    integer :: i_left, i_middle, id
    i_left=int(energy/pdf%delta_energy)
    i_middle=i_left+1
    id=get_probabilities(pdf, i_left, i_middle, energy)
  end function get_reaction

  subroutine sum_cross_sections1(limits, records, energy, n, total, i)
    real(kind(1.d0)), intent(in) :: energy
    real(kind(1.d0)), intent(inout) :: total
    real(kind(1.d0)), intent(inout), dimension(:) :: limits
    integer, intent(in) :: n, i
    real(kind(1.d0)), allocatable :: records(:, :)
    real(kind(1.d0)) :: r
    r=linear_interpolation(records, energy, n, 1, 2)
    limits(i)=r+limits(i-1)
    total=total+r
  end subroutine sum_cross_sections1

  subroutine create_energy_range(this, endf, energy_min, energy_max, delta_energy)
    type(cross_section_probability), intent(inout) :: this
    type(tape), intent(in) :: endf
    real(kind(1.d0)), intent(in) :: energy_min, energy_max, delta_energy
    real(kind(1.d0)) :: energy, ionization_energy
    integer :: size, n, i, j, n1
    n=int((energy_max-energy_min)/delta_energy)
    n1=0

    ! Remove ionization energies which are lower than cut-off energy
    do i=1, endf%mf23%n_ionization
       if(endf%mf23%ionization_energies(i)<cut_off_energy) then
          n1=n1+1
       end if
    end do

    i=1
    i=i+n1
    n=n-n1

    if(energy_max>=energy_threshold_pair_elec) then
       size=4+endf%mf23%n_ionization
       n=n+size
    else if(energy_max>=energy_threshold_pair_nuc) then
       size=3+endf%mf23%n_ionization
       n=n+size-2
    else
       size=2+endf%mf23%n_ionization
       n=n+size-2
    end if

    allocate(this%energy_range(n))
    j=1

    energy=delta_energy

    do while(i<=endf%mf23%n_ionization)
       ionization_energy=endf%mf23%ionization_energies(i)

       if(ionization_energy<energy) then
          this%energy_range(j)=ionization_energy
          i=i+1
       else
          this%energy_range(j)=energy
          energy=energy+delta_energy
       end if
       j=j+1
    end do

    if(energy_max>=energy_threshold_pair_nuc) then
       do while(energy<energy_threshold_pair_nuc)
          this%energy_range(j)=energy
          energy=energy+delta_energy
          j=j+1
       end do

       this%energy_range(j)=energy_threshold_pair_nuc
       j=j+1
       energy=energy+delta_energy
    end if

    if(energy_max>=energy_threshold_pair_elec) then
       do while(energy<=energy_threshold_pair_elec)
          this%energy_range(j)=energy
          energy=energy+delta_energy
          j=j+1
       end do
    end if

    do while(energy<=energy_max)
       this%energy_range(j)=energy
       energy=energy+delta_energy
       j=j+1
    end do

  end subroutine create_energy_range

  subroutine calculate_probabilities(endf, energy, probabilities, reaction_ids)
    type(tape), intent(in) :: endf
    real(kind(1.d0)), intent(in) :: energy
    real(kind(1.d0)), intent(inout), allocatable :: probabilities(:)
    integer, intent(inout), allocatable :: reaction_ids(:)
    real(kind(1.d0)) :: r, total
    integer, dimension(2) :: scattering_ids
    integer, dimension(2) :: pair_production_ids
    integer :: i, reaction_id, pair_production_size, to
    real(kind(1.d0)), dimension(2) :: coherent_and_incoherent
    real(kind(1.d0)), dimension(2) :: pair_production_cross_sections
    real(kind(1.d0)), allocatable :: ionization_cross_sections(:)
    pair_production_size=0
    i=2
    r=0.0_8
    total=0.0_8
    reaction_id=0

    total=linear_interpolation(endf%mf23%coherent_scattering% &
         records, energy, endf%mf23%coherent_scattering%n, 1, 2)
    coherent_and_incoherent(1)=total
    scattering_ids(1)=502

    call sum_cross_sections1(coherent_and_incoherent, endf%mf23% &
         incoherent_scattering%records, energy, &
         endf%mf23%incoherent_scattering%n, total, 2)
    scattering_ids(2)=504

    ! if(energy>=endf%mf23%pair_formation_elec%records(1, 1)) then
    !    pair_production_size=pair_production_size+1
    !    pair_production_ids(pair_production_size)=515
    !    r=linear_interpolation(endf%mf23%pair_formation_elec% &
    !         records, energy, endf%mf23%pair_formation_elec%n, 1, 2)
    !    total=total+r
    !    pair_production_cross_sections(pair_production_size)=total
    ! end if

    ! if(energy>=endf%mf23%pair_formation_nuc%records(1, 1)) then
    !    pair_production_size=pair_production_size+1
    !    pair_production_ids(pair_production_size)=517
    !    r=linear_interpolation(endf%mf23%pair_formation_nuc% &
    !         records, energy, endf%mf23%pair_formation_nuc%n, 1, 2)
    !    total=total+r
    !    pair_production_cross_sections(pair_production_size)=total
    ! end if

    ! Compare energy to largest ionization value. If it is equal or
    ! larger, all ionization reactions can be included.
    if(energy>=endf%mf23%ionization_energies(endf%mf23%n_ionization)) then
       to=endf%mf23%n_ionization
    else
       to=binary_search_1d(endf%mf23%ionization_energies, energy, &
            endf%mf23%n_ionization)
    end if

    ! allocate(reaction_ids(2+pair_production_size+to))
    allocate(ionization_cross_sections(to))

    do i=1, to
       r=linear_interpolation(endf%mf23%photo_ionization(endf%mf23% &
            n_ionization-i+1)%records, energy, endf%mf23% &
            photo_ionization(endf%mf23%n_ionization-i+1)%n, 1, 2)
       total=total+r
       ionization_cross_sections(i)=total
    end do

    if(energy>=endf%mf23%pair_formation_elec%records(1, 1)) then
       pair_production_size=pair_production_size+1
       pair_production_ids(pair_production_size)=515
       r=linear_interpolation(endf%mf23%pair_formation_elec% &
            records, energy, endf%mf23%pair_formation_elec%n, 1, 2)
       total=total+r
       pair_production_cross_sections(pair_production_size)=total
    end if

    if(energy>=endf%mf23%pair_formation_nuc%records(1, 1)) then
       pair_production_size=pair_production_size+1
       pair_production_ids(pair_production_size)=517
       r=linear_interpolation(endf%mf23%pair_formation_nuc% &
            records, energy, endf%mf23%pair_formation_nuc%n, 1, 2)
       total=total+r
       pair_production_cross_sections(pair_production_size)=total
    end if

    allocate(reaction_ids(2+pair_production_size+to))
    allocate(probabilities(2+pair_production_size+to))

    do i=1, 2
       probabilities(i)=coherent_and_incoherent(i)/total
       reaction_ids(i)=scattering_ids(i)
    end do

    do i=1, to
       probabilities(i+2)=ionization_cross_sections(i)/total
       reaction_ids(i+2)=i
    end do

    do i=1, pair_production_size

       probabilities(i+2+to)=pair_production_cross_sections(i)/total
       reaction_ids(i+2+to)=pair_production_ids(i)
    end do

    ! print *, probabilities
    print *, energy, reaction_ids
  end subroutine calculate_probabilities

  subroutine create_cross_section_probability(this, endf, energy_min, energy_max)
    type(cross_section_probability), intent(inout) :: this
    type(tape), intent(in) :: endf
    real(kind(1.d0)), intent(in) :: energy_min, energy_max
    real(kind(1.d0)) :: delta_energy
    integer :: n, i, id
    delta_energy=1000.0_8
    this%delta_energy=delta_energy
    call create_energy_range(this, endf, energy_min, energy_max, delta_energy)
    n=size(this%energy_range)
    allocate(this%pdf(n))

    do i=1, n
       ! print *, this%energy_range(i)
       call calculate_probabilities(endf, this%energy_range(i), this%pdf(i)%pdf, this%pdf(i)%reaction_ids)
    end do
    ! id=get_reaction(5.55E5_8, this)
    id=get_reaction(7.4E3_8, this)
    print *, id
    ! id=get_reaction(i*delta_energy, this)

    ! do i=1, n-2
    !    energy=i*delta_energy+500
    !    id=get_reaction(energy, this)

    ! end do

  end subroutine create_cross_section_probability

end module cross_section_pdf
