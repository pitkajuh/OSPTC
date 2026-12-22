module material_type
  use random
  use interpolate
  use tape_type
  use constants, only: meters_per_centimeter
  implicit none

  type :: materials
     class(material), allocatable :: material_array
  end type materials

  type, abstract :: material
     integer :: n
     integer :: id
     real(kind(1.d0)) :: density
     real(kind(1.d0)), allocatable :: mu(:, :)
     type(tape) :: endf
   contains
     procedure(create_intf), deferred :: create
     procedure, public :: get_mu_value
     procedure :: material_destructor
  end type material

  abstract interface
     subroutine create_intf(this)
       import material
       class(material), intent(inout) :: this
     end subroutine create_intf
  end interface

  type, extends(material) :: steel
   contains
     procedure, pass :: create => create_steel
     final :: destructor_steel
  end type steel

  type, extends(material) :: iodine
   contains
     procedure, pass :: create => create_iodine
     final :: destructor_iodine
  end type iodine

  type, extends(material) :: sodium
   contains
     procedure, pass :: create => create_sodium
     final :: destructor_sodium
  end type sodium

  type, extends(material) :: titanium
   contains
     procedure, pass :: create => create_titanium
     final :: destructor_titanium
  end type titanium

  type, extends(material) :: nitrogen
   contains
     procedure, pass :: create => create_nitrogen
     final :: destructor_nitrogen
  end type nitrogen

  type, extends(material) :: hydrogen
   contains
     procedure, pass :: create => create_hydrogen
     final :: destructor_hydrogen
  end type hydrogen

  type, extends(material) :: oxygen
   contains
     procedure, pass :: create => create_oxygen
     final :: destructor_oxygen
  end type oxygen

contains

  subroutine destructor_steel(this)
    type(steel), intent(inout) :: this
    call this%material_destructor()
  end subroutine destructor_steel

  subroutine destructor_iodine(this)
    type(iodine), intent(inout) :: this
    call this%material_destructor()
  end subroutine destructor_iodine

  subroutine destructor_sodium(this)
    type(sodium), intent(inout) :: this
    call this%material_destructor()
  end subroutine destructor_sodium

  subroutine destructor_titanium(this)
    type(titanium), intent(inout) :: this
    call this%material_destructor()
  end subroutine destructor_titanium

  subroutine destructor_nitrogen(this)
    type(nitrogen), intent(inout) :: this
    call this%material_destructor()
  end subroutine destructor_nitrogen

  subroutine destructor_hydrogen(this)
    type(hydrogen), intent(inout) :: this
    call this%material_destructor()
  end subroutine destructor_hydrogen

  subroutine destructor_oxygen(this)
    type(oxygen), intent(inout) :: this
    call this%material_destructor()
  end subroutine destructor_oxygen

  subroutine material_destructor(this)
    class(material), intent(inout) :: this

    if(allocated(this%mu)) then
       deallocate(this%mu)
    end if
  end subroutine material_destructor

  function get_mu_value(this, energy) result(mu_value)
    class(material), intent(in) :: this
    real(kind(1.d0)) :: energy, mu_value
    mu_value=linear_interpolation(this%mu, energy, this%n, 1, 2)
  end function get_mu_value

  subroutine get_ionization_energies(this)
    class(material), intent(inout) :: this
    integer :: i
    i=1

    allocate(this%endf%mf23%ionization_energies(this%endf%mf23%n_ionization))

    do i=1, this%endf%mf23%n_ionization
       this%endf%mf23%ionization_energies(i)=this%endf%mf23% &
            photo_ionization(this%endf%mf23%n_ionization-i+1)%header(1, 2)
    end do

  end subroutine get_ionization_energies

  subroutine process_mu_values(this)
    class(material), intent(inout) :: this
    integer :: i
    real(kind(1.d0)) :: new_value1, new_value2, new_energy
    do i=1, this%n
       ! Change from MeV to eV
       new_energy=this%mu(1, i)*1E6_8
       new_value1=meters_per_centimeter/(this%mu(2, i)*this%density)
       new_value2=meters_per_centimeter/(this%mu(3, i)*this%density)
       this%mu(1, i)=new_energy
       this%mu(2, i)=-1*new_value1
       this%mu(3, i)=-1*new_value2
    end do
  end subroutine process_mu_values

  subroutine create_steel(this)
    class(steel), intent(inout) :: this
    this%density=7.874
    this%id=26
    print *, "Create steel"
    call read_tape(this%endf, 'cross-sections/photoat-026_Fe_000.endf', 26)
    this%n=37
    allocate(this%mu(3, 37))
    call get_ionization_energies(this)
    ! Taken from https://physics.nist.gov/PhysRefData/XrayMassCoef/ElemTab/z26.html
    ! Energy (MeV), μ/ρ (cm2/g), μ_en/ρ (cm2/g)
    this%mu=reshape([1.00000E-03,9.085E+03,9.052E+03,&
         1.50000E-03,3.399E+03,3.388E+03,2.00000E-03,1.626E+03,1.620E+03,&
         3.00000E-03,5.576E+02,5.535E+02,4.00000E-03,2.567E+02,2.536E+02,&
         5.00000E-03,1.398E+02,1.372E+02,6.00000E-03,8.484E+01,8.265E+01,&
         ! 7.11200E-03,5.319E+01,5.133E+01,&
         7.11200E-03,4.076E+02,2.978E+02,8.00000E-03,3.056E+02,2.316E+02,&
         1.00000E-02,1.706E+02,1.369E+02,1.50000E-02,5.708E+01,4.896E+01,&
         2.00000E-02,2.568E+01,2.260E+01,3.00000E-02,8.176E+00,7.251E+00,&
         4.00000E-02,3.629E+00,3.155E+00,5.00000E-02,1.958E+00,1.638E+00,&
         6.00000E-02,1.205E+00,9.555E-01,8.00000E-02,5.952E-01,4.104E-01,&
         1.00000E-01,3.717E-01,2.177E-01,1.50000E-01,1.964E-01,7.961E-02,&
         2.00000E-01,1.460E-01,4.825E-02,3.00000E-01,1.099E-01,3.361E-02,&
         4.00000E-01,9.400E-02,3.039E-02,5.00000E-01,8.414E-02,2.914E-02,&
         6.00000E-01,7.704E-02,2.836E-02,8.00000E-01,6.699E-02,2.714E-02,&
         1.00000E+00,5.995E-02,2.603E-02,1.25000E+00,5.350E-02,2.472E-02,&
         1.50000E+00,4.883E-02,2.360E-02,2.00000E+00,4.265E-02,2.199E-02,&
         3.00000E+00,3.621E-02,2.042E-02,4.00000E+00,3.312E-02,1.990E-02,&
         5.00000E+00,3.146E-02,1.983E-02,6.00000E+00,3.057E-02,1.997E-02,&
         8.00000E+00,2.991E-02,2.050E-02,1.00000E+01,2.994E-02,2.108E-02,&
         1.50000E+01,3.092E-02,2.221E-02,2.00000E+01,3.224E-02,2.292E-02],shape=[3, 37])

    call process_mu_values(this)
  end subroutine create_steel

  subroutine create_iodine(this)
    class(iodine), intent(inout) :: this
    this%density=4.930
    this%id=53
    print *, "Create iodine"
    call read_tape(this%endf, 'cross-sections/photoat-053_I_000.endf', 53)
    this%n=48
    allocate(this%mu(3, 48))
    call get_ionization_energies(this)

    ! Energy (MeV), μ/ρ (cm2/g), μ_en/ρ (cm2/g)
    this%mu=reshape([1.00000E+03,9.096E+03,9.078E+03,&
         1.03542E+03,8.465E+03,8.448E+03,1.07210E+03,7.863E+03,7.847E+03,&
         1.07210E+03,8.198E+03,8.181E+03,1.50000E+03,3.919E+03,3.908E+03,&
         2.00000E+03,1.997E+03,1.988E+03,3.00000E+03,7.420E+02,7.351E+02,&
         4.00000E+03,3.607E+02,3.548E+02,4.55710E+03,2.592E+02,2.537E+02,&
         4.55710E+03,7.550E+02,7.121E+02,4.70229E+03,7.123E+02,6.724E+02,&
         4.85210E+03,6.636E+02,6.270E+02,4.85210E+03,8.943E+02,8.375E+02,&
         5.00000E+03,8.430E+02,7.903E+02,5.18810E+03,7.665E+02,7.198E+02,&
         5.18810E+03,8.837E+02,8.283E+02,6.00000E+03,6.173E+02,5.822E+02,&
         8.00000E+03,2.922E+02,2.777E+02,1.00000E+04,1.626E+02,1.548E+02,&
         1.50000E+04,5.512E+01,5.208E+01,2.00000E+04,2.543E+01,2.363E+01,&
         3.00000E+04,8.561E+00,7.622E+00,3.31694E+04,6.553E+00,5.744E+00,&
         3.31694E+04,3.582E+01,1.188E+01,4.00000E+04,2.210E+01,9.616E+00,&
         5.00000E+04,1.232E+01,6.573E+00,6.00000E+04,7.579E+00,4.518E+00,&
         8.00000E+04,3.510E+00,2.331E+00,1.00000E+05,1.942E+00,1.342E+00,&
         1.50000E+05,6.978E-01,4.742E-01,2.00000E+05,3.663E-01,2.295E-01,&
         3.00000E+05,1.771E-01,9.257E-02,4.00000E+05,1.217E-01,5.650E-02,&
         5.00000E+05,9.701E-02,4.267E-02,6.00000E+05,8.313E-02,3.598E-02,&
         8.00000E+05,6.749E-02,2.962E-02,1.00000E+06,5.841E-02,2.646E-02,&
         1.25000E+06,5.111E-02,2.399E-02,1.50000E+06,4.647E-02,2.243E-02,&
         2.00000E+06,4.124E-02,2.092E-02,3.00000E+06,3.716E-02,2.059E-02,&
         4.00000E+06,3.607E-02,2.142E-02,5.00000E+06,3.608E-02,2.250E-02,&
         6.00000E+06,3.655E-02,2.357E-02,8.00000E+06,3.815E-02,2.553E-02,&
         1.00000E+07,4.002E-02,2.714E-02,1.50000E+07,4.455E-02,2.980E-02,&
         2.00000E+07,4.823E-02,3.101E-02],shape=[3,48])
    call process_mu_values(this)
  end subroutine create_iodine

  subroutine create_sodium(this)
    class(sodium),intent(inout) :: this
    this%density=9.710E-01
    this%id=11
    print *, "Create sodium"
    call read_tape(this%endf, 'cross-sections/photoat-011_Na_000.endf', 11)
    this%n=39
    allocate(this%mu(3, 39))
    call get_ionization_energies(this)

    ! Energy (MeV), μ/ρ (cm2/g), μ_en/ρ (cm2/g)
    this%mu=reshape([1.00000E+03,6.542E+02,6.522E+02,&
         1.03542E+03,5.960E+02,5.941E+02,1.07210E+03,5.429E+02,5.410E+02,&
         1.07210E+03,6.435E+03,6.320E+03,1.50000E+03,3.194E+03,3.151E+03,&
         2.00000E+03,1.521E+03,1.504E+03,3.00000E+03,5.070E+02,5.023E+02,&
         4.00000E+03,2.261E+02,2.238E+02,5.00000E+03,1.194E+02,1.178E+02,&
         6.00000E+03,7.030E+01,6.915E+01,8.00000E+03,3.018E+01,2.941E+01,&
         1.00000E+04,1.557E+01,1.499E+01,1.50000E+04,4.694E+00,4.313E+00,&
         2.00000E+04,2.057E+00,1.759E+00,3.00000E+04,7.197E-01,4.928E-01,&
         4.00000E+04,3.969E-01,2.031E-01,5.00000E+04,2.804E-01,1.063E-01,&
         6.00000E+04,2.268E-01,6.625E-02,8.00000E+04,1.796E-01,3.761E-02,&
         1.00000E+05,1.585E-01,2.931E-02,1.50000E+05,1.335E-01,2.579E-02,&
         2.00000E+05,1.199E-01,2.635E-02,3.00000E+05,1.029E-01,2.771E-02,&
         4.00000E+05,9.185E-02,2.833E-02,5.00000E+05,8.372E-02,2.845E-02,&
         6.00000E+05,7.736E-02,2.830E-02,8.00000E+05,6.788E-02,2.760E-02,&
         1.00000E+06,6.100E-02,2.669E-02,1.25000E+06,5.454E-02,2.549E-02,&
         1.50000E+06,4.968E-02,2.437E-02,2.00000E+06,4.282E-02,2.249E-02,&
         3.00000E+06,3.487E-02,1.997E-02,4.00000E+06,3.037E-02,1.842E-02,&
         5.00000E+06,2.753E-02,1.743E-02,6.00000E+06,2.559E-02,1.675E-02,&
         8.00000E+06,2.319E-02,1.595E-02,1.00000E+07,2.181E-02,1.552E-02,&
         1.50000E+07,2.023E-02,1.508E-02,2.00000E+07,1.970E-02,1.496E-02],shape=[3, 39])
    call process_mu_values(this)
  end subroutine create_sodium

  subroutine create_titanium(this)
    class(titanium), intent(inout) :: this
    this%density=4.540
    this%id=22
    print*, "Create titanium"
    call read_tape(this%endf, 'cross-sections/photoat-022_Ti_000.endf', 22)
    this%n=38
    allocate(this%mu(3, 38))
    call get_ionization_energies(this)

    ! Energy (MeV), μ/ρ (cm2/g), μ_en/ρ (cm2/g)
    this%mu=reshape([1.00000E+03,5.869E+03,5.860E+03,&
         1.50000E+03,2.096E+03,2.091E+03,2.00000E+03,9.860E+02,9.824E+02,&
         3.00000E+03,3.323E+02,3.295E+02,4.00000E+03,1.517E+02,1.494E+02,&
         4.96640E+03,8.380E+01,8.188E+01,4.96640E+03,6.878E+02,5.684E+02,&
         5.00000E+03,6.838E+02,5.657E+02,6.00000E+03,4.323E+02,3.691E+02,&
         8.00000E+03,2.023E+02,1.793E+02,1.00000E+04,1.107E+02,1.001E+02,&
         1.50000E+04,3.587E+01,3.311E+01,2.00000E+04,1.585E+01,1.465E+01,&
         3.00000E+04,4.972E+00,4.488E+00,4.00000E+04,2.214E+00,1.904E+00,&
         5.00000E+04,1.213E+00,9.737E-01,6.00000E+04,7.661E-01,5.634E-01,&
         8.00000E+04,4.052E-01,2.422E-01,1.00000E+05,2.721E-01,1.312E-01,&
         1.50000E+05,1.649E-01,5.393E-02,2.00000E+05,1.314E-01,3.726E-02,&
         3.00000E+05,1.043E-01,3.007E-02,4.00000E+05,9.081E-02,2.864E-02,&
         5.00000E+05,8.191E-02,2.804E-02,6.00000E+05,7.529E-02,2.756E-02,&
         8.00000E+05,6.572E-02,2.661E-02,1.00000E+06,5.891E-02,2.561E-02,&
         1.25000E+06,5.263E-02,2.439E-02,1.50000E+06,4.801E-02,2.330E-02,&
         2.00000E+06,4.180E-02,2.166E-02,3.00000E+06,3.512E-02,1.989E-02,&
         4.00000E+06,3.173E-02,1.913E-02,5.00000E+06,2.982E-02,1.884E-02,&
         6.00000E+06,2.868E-02,1.879E-02,8.00000E+06,2.759E-02,1.899E-02,&
         1.00000E+07,2.727E-02,1.933E-02,1.50000E+07,2.762E-02,2.013E-02,&
         2.00000E+07,2.844E-02,2.067E-02],shape=[3,38])
    call process_mu_values(this)
  end subroutine create_titanium

  subroutine create_nitrogen(this)
    class(nitrogen), intent(inout) :: this
    this%density=1.165E-03
    this%id=7
    print *, "Create nitrogen"
    call read_tape(this%endf, 'cross-sections/photoat-007_N_000.endf', 7)
    this%n=36
    allocate(this%mu(3, 36))
    call get_ionization_energies(this)

    ! Energy (MeV), μ/ρ (cm2/g), μ_en/ρ (cm2/g)
    this%mu=reshape([1.00000E-03,3.311E+03,3.306E+03,&
         1.50000E-03,1.083E+03,1.080E+03,2.00000E-03,4.769E+02,4.755E+02,&
         3.00000E-03,1.456E+02,1.447E+02,4.00000E-03,6.166E+01,6.094E+01,&
         5.00000E-03,3.144E+01,3.086E+01,6.00000E-03,1.809E+01,1.759E+01,&
         8.00000E-03,7.562E+00,7.170E+00,1.00000E-02,3.879E+00,3.545E+00,&
         1.50000E-02,1.236E+00,9.715E-01,2.00000E-02,6.178E-01,3.867E-01,&
         3.00000E-02,3.066E-01,1.099E-01,4.00000E-02,2.288E-01,5.051E-02,&
         5.00000E-02,1.980E-01,3.217E-02,6.00000E-02,1.817E-01,2.548E-02,&
         8.00000E-02,1.639E-01,2.211E-02,1.00000E-01,1.529E-01,2.231E-02,&
         1.50000E-01,1.353E-01,2.472E-02,2.00000E-01,1.233E-01,2.665E-02,&
         3.00000E-01,1.068E-01,2.873E-02,4.00000E-01,9.557E-02,2.952E-02,&
         5.00000E-01,8.719E-02,2.969E-02,6.00000E-01,8.063E-02,2.956E-02,&
         8.00000E-01,7.081E-02,2.886E-02,1.00000E+00,6.364E-02,2.792E-02,&
         1.25000E+00,5.693E-02,2.669E-02,1.50000E+00,5.180E-02,2.550E-02,&
         2.00000E+00,4.450E-02,2.347E-02,3.00000E+00,3.579E-02,2.057E-02,&
         4.00000E+00,3.073E-02,1.867E-02,5.00000E+00,2.742E-02,1.734E-02,&
         6.00000E+00,2.511E-02,1.639E-02,8.00000E+00,2.209E-02,1.512E-02,&
         1.00000E+01,2.024E-02,1.434E-02,1.50000E+01,1.782E-02,1.332E-02,&
         2.00000E+01,1.673E-02,1.285E-02],shape=[3,36])
    call process_mu_values(this)
  end subroutine create_nitrogen

  subroutine create_hydrogen(this)
    class(hydrogen), intent(inout) :: this
    this%density=8.375E-05
    this%id=1
    print *, "Create hydrogen"
    call read_tape(this%endf, 'cross-sections/photoat-001_H_000.endf', 1)
    this%n=36
    allocate(this%mu(3, 36))
    call get_ionization_energies(this)

    ! Energy (MeV), μ/ρ (cm2/g), μ_en/ρ (cm2/g)
    this%mu=reshape([1.00000E-03,7.217E+00,6.820E+00,&
         1.50000E-03,2.148E+00,1.752E+00,2.00000E-03,1.059E+00,6.643E-01,&
         3.00000E-03,5.612E-01,1.693E-01,4.00000E-03,4.546E-01,6.549E-02,&
         5.00000E-03,4.193E-01,3.278E-02,6.00000E-03,4.042E-01,1.996E-02,&
         8.00000E-03,3.914E-01,1.160E-02,1.00000E-02,3.854E-01,9.849E-03,&
         1.50000E-02,3.764E-01,1.102E-02,2.00000E-02,3.695E-01,1.355E-02,&
         3.00000E-02,3.570E-01,1.863E-02,4.00000E-02,3.458E-01,2.315E-02,&
         5.00000E-02,3.355E-01,2.709E-02,6.00000E-02,3.260E-01,3.053E-02,&
         8.00000E-02,3.091E-01,3.620E-02,1.00000E-01,2.944E-01,4.063E-02,&
         1.50000E-01,2.651E-01,4.813E-02,2.00000E-01,2.429E-01,5.254E-02,&
         3.00000E-01,2.112E-01,5.695E-02,4.00000E-01,1.893E-01,5.860E-02,&
         5.00000E-01,1.729E-01,5.900E-02,6.00000E-01,1.599E-01,5.875E-02,&
         8.00000E-01,1.405E-01,5.739E-02,1.00000E+00,1.263E-01,5.556E-02,&
         1.25000E+00,1.129E-01,5.311E-02,1.50000E+00,1.027E-01,5.075E-02,&
         2.00000E+00,8.769E-02,4.650E-02,3.00000E+00,6.921E-02,3.992E-02,&
         4.00000E+00,5.806E-02,3.523E-02,5.00000E+00,5.049E-02,3.174E-02,&
         6.00000E+00,4.498E-02,2.905E-02,8.00000E+00,3.746E-02,2.515E-02,&
         1.00000E+01,3.254E-02,2.247E-02,1.50000E+01,2.539E-02,1.837E-02,&
         2.00000E+01,2.153E-02,1.606E-02],shape=[3,36])
    call process_mu_values(this)
  end subroutine create_hydrogen

  subroutine create_oxygen(this)
    class(oxygen), intent(inout) :: this
    this%density=1.332E-03
    this%id=8
    print *, "Create oxygen"
    call read_tape(this%endf, 'cross-sections/photoat-008_O_000.endf', 8)
    this%n=36
    allocate(this%mu(3, 36))
    call get_ionization_energies(this)

    ! Energy (MeV), μ/ρ (cm2/g), μ_en/ρ (cm2/g)
    this%mu=reshape([1.00000E-03,4.590E+03,4.576E+03,&
         1.50000E-03,1.549E+03,1.545E+03,2.00000E-03,6.949E+02,6.926E+02,&
         3.00000E-03,2.171E+02,2.158E+02,4.00000E-03,9.315E+01,9.221E+01,&
         5.00000E-03,4.790E+01,4.715E+01,6.00000E-03,2.770E+01,2.708E+01,&
         8.00000E-03,1.163E+01,1.116E+01,1.00000E-02,5.952E+00,5.565E+00,&
         1.50000E-02,1.836E+00,1.545E+00,2.00000E-02,8.651E-01,6.179E-01,&
         3.00000E-02,3.779E-01,1.729E-01,4.00000E-02,2.585E-01,7.530E-02,&
         5.00000E-02,2.132E-01,4.414E-02,6.00000E-02,1.907E-01,3.207E-02,&
         8.00000E-02,1.678E-01,2.468E-02,1.00000E-01,1.551E-01,2.355E-02,&
         1.50000E-01,1.361E-01,2.506E-02,2.00000E-01,1.237E-01,2.679E-02,&
         3.00000E-01,1.070E-01,2.877E-02,4.00000E-01,9.566E-02,2.953E-02,&
         5.00000E-01,8.729E-02,2.971E-02,6.00000E-01,8.070E-02,2.957E-02,&
         8.00000E-01,7.087E-02,2.887E-02,1.00000E+00,6.372E-02,2.794E-02,&
         1.25000E+00,5.697E-02,2.669E-02,1.50000E+00,5.185E-02,2.551E-02,&
         2.00000E+00,4.459E-02,2.350E-02,3.00000E+00,3.597E-02,2.066E-02,&
         4.00000E+00,3.100E-02,1.882E-02,5.00000E+00,2.777E-02,1.757E-02,&
         6.00000E+00,2.552E-02,1.668E-02,8.00000E+00,2.263E-02,1.553E-02,&
         1.00000E+01,2.089E-02,1.483E-02,1.50000E+01,1.866E-02,1.396E-02,&
         2.00000E+01,1.770E-02,1.360E-02],shape=[3,36])
    call process_mu_values(this)
  end subroutine create_oxygen
end module material_type
