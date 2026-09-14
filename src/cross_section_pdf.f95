module cross_section_pdf
  use tape_type
  implicit none

  type :: probability_distribution
     real(kind(1.d0)), allocatable :: pdf(:, :)
   ! contains
   !   ! get value
  end type probability_distribution

  type :: cross_section_probability
     type(probability_distribution) :: coherent_scattering
     type(probability_distribution) :: incoherent_scattering
     type(probability_distribution), allocatable :: pair_production(:)
     type(probability_distribution), allocatable :: photo_ionization(:)

   ! contains



  end type cross_section_probability


contains

  ! subroutine sum_cross_sections(limits, records, energy, n, total, i)
  !   real(kind(1.d0)), intent(in) :: energy
  !   real(kind(1.d0)), intent(inout) :: total
  !   real(kind(1.d0)), intent(inout), dimension(:) :: limits
  !   integer, intent(in) :: n, i
  !   real(kind(1.d0)), allocatable :: records(:, :)
  !   real(kind(1.d0)) :: r
  !   r=linear_interpolation(records, energy, n, 1, 2)
  !   limits(i)=r+limits(i-1)
  !   total=total+r

  !   this%limits(1, i)=energy
  !   this%limits (2, i)=total


  ! end subroutine sum_cross_sections

  ! function scattering_reactions(this, endf, energy, i) result(total)
  !   type(cross_section_probability), intent(inout) :: this
  !   type(tape), intent(in) :: endf
  !   integer, intent(in) :: i
  !   real(kind(1.d0)), intent(in) :: energy
  !   real(kind(1.d0)) :: total
  !   real(kind(1.d0)), dimension(2) :: coherent_and_incoherent
  !   ! integer, dimension(2) :: scattering_ids

  !   total=linear_interpolation(endf%mf23%coherent_scattering% &
  !        records, energy, endf%mf23%coherent_scattering%n, 1, 2)
  !   ! this%coherent_scattering(i)=total
  !   this%coherent_scattering(1, i)=energy
  !   this%coherent_scattering(2, i)=total
  !   ! scattering_ids(1)=502

  !   call sum_cross_sections(this%incoherent_scattering, endf%mf23% &
  !        incoherent_scattering%records, energy, &
  !        endf%mf23%incoherent_scattering%n, total, i)
  !   ! scattering_ids(2)=504
  ! end function scattering_reactions

  subroutine sum_cross_sections(limits, records, energy, n, total, i)
    real(kind(1.d0)), intent(in) :: energy
    real(kind(1.d0)), intent(inout) :: total
    real(kind(1.d0)), intent(inout), dimension(:) :: limits
    integer, intent(in) :: n, i
    real(kind(1.d0)), allocatable :: records(:, :)
    real(kind(1.d0)) :: r
    r=linear_interpolation(records, energy, n, 1, 2)
    limits(i)=r+limits(i-1)
    total=total+r
  end subroutine sum_cross_sections

  subroutine select_reaction1(endf, energy)! result(reaction_id)
    type(tape), intent(in) :: endf
    real(kind(1.d0)), intent(in) :: energy
    real(kind(1.d0)) :: r, total, random_value
    integer, dimension(2) :: scattering_ids
    integer, dimension(2) :: pair_production_ids
    integer :: i, reaction_id, pair_production_size, to
    real(kind(1.d0)), dimension(2) :: coherent_and_incoherent
    real(kind(1.d0)), dimension(2) :: pair_production_cross_sections
    real(kind(1.d0)), allocatable :: ionization_cross_sections(:)
    real(kind(1.d0)), allocatable :: cross_sections(:)
    pair_production_size=0
    i=2
    r=0.0_8
    total=0.0_8
    reaction_id=0

    total=linear_interpolation(endf%mf23%coherent_scattering% &
         records, energy, endf%mf23%coherent_scattering%n, 1, 2)
    coherent_and_incoherent(1)=total
    ! scattering_ids(1)=502

    call sum_cross_sections(coherent_and_incoherent, endf%mf23% &
         incoherent_scattering%records, energy, &
         endf%mf23%incoherent_scattering%n, total, 2)
    ! scattering_ids(2)=504

    if(energy>=endf%mf23%pair_formation_elec%records(1, 1)) then
       pair_production_size=pair_production_size+1
       ! pair_production_ids(pair_production_size)=515
       r=linear_interpolation(endf%mf23%pair_formation_elec% &
            records, energy, endf%mf23%pair_formation_elec%n, 1, 2)
       total=total+r
       pair_production_cross_sections(pair_production_size)=total
    end if

    if(energy>=endf%mf23%pair_formation_nuc%records(1, 1)) then
       pair_production_size=pair_production_size+1
       ! pair_production_ids(pair_production_size)=517
       r=linear_interpolation(endf%mf23%pair_formation_nuc% &
            records, energy, endf%mf23%pair_formation_nuc%n, 1, 2)
       total=total+r
       pair_production_cross_sections(pair_production_size)=total
    end if

    ! Compare energy to largest ionization value. If it is equal or
    ! larger, all ionization reactions can be included.
    if(energy>=endf%mf23%ionization_energies(endf%mf23%n_ionization)) then
       to=endf%mf23%n_ionization
    else
       to=binary_search_1d(endf%mf23%ionization_energies, energy, &
            endf%mf23%n_ionization)
    end if

    allocate(ionization_cross_sections(to))

    do i=1, to
       r=linear_interpolation(endf%mf23%photo_ionization(endf%mf23% &
            n_ionization-i+1)%records, energy, endf%mf23% &
            photo_ionization(endf%mf23%n_ionization-i+1)%n, 1, 2)
       total=total+r
       ionization_cross_sections(i)=total
    end do

    allocate(cross_sections(2+pair_production_size+to))

    ! random_value=std_uniform_distribution()

    ! do i=1, 2
    !    if(random_value<coherent_and_incoherent(i)/total) then
    !       deallocate(ionization_cross_sections)
    !       reaction_id=scattering_ids(i)
    !       return
    !    end if
    ! end do

    ! do i=1, pair_production_size
    !    if(random_value<pair_production_cross_sections(i)/total) then
    !       deallocate(ionization_cross_sections)
    !       reaction_id=pair_production_ids(i)
    !       return
    !    end if
    ! end do

    ! do i=1, to
    !    if(random_value<ionization_cross_sections(i)/total) then
    !       reaction_id=i
    !       deallocate(ionization_cross_sections)
    !       return
    !    end if
    ! end do
  end subroutine select_reaction1

  subroutine create_cross_section_probability(this, endf, energy_min, energy_max)
    type(cross_section_probability), intent(inout) :: this
    type(tape), intent(in) :: endf
    real(kind(1.d0)), intent(in) :: energy_min, energy_max
    real(kind(1.d0)) :: delta_energy, total
    integer :: n, i
    delta_energy=1000.0_8
    total=0.0_8
    n=int((energy_max-energy_min)/delta_energy)
    allocate(this%coherent_scattering%pdf(n, n))
    allocate(this%incoherent_scattering%pdf(n, n))

    do i=1, n
       print *, i*delta_energy
       call select_reaction1(endf, i*delta_energy)
       ! total=scattering_reactions(this, endf, i*delta_energy, i)
    end do
  end subroutine create_cross_section_probability


end module cross_section_pdf
