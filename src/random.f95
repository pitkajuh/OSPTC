module random
  implicit none

contains

  subroutine create_random_seed(seed_value)
    integer, allocatable, intent(inout) :: seed_value(:)
    integer :: n, clock_value

    call random_seed(size=n)
    allocate(seed_value(n))
    call system_clock(count=clock_value)
    seed_value=clock_value
    call random_seed(put=seed_value)
    print *, "Using seed value ", seed_value(1)
  end subroutine create_random_seed

  subroutine set_seed(seed_value, user_seed)
    integer, allocatable, intent(inout) :: seed_value(:)
    integer, intent(inout) :: user_seed
    integer :: n

    call random_seed(size=n)
    allocate(seed_value(n))
    seed_value=user_seed
    call random_seed(put=seed_value)
    print *, "Using seed value ", seed_value(1)
  end subroutine set_seed

  function std_uniform_distribution()
    real(kind(1.d0)) :: std_uniform_distribution, rnd
    call random_number(rnd)
    std_uniform_distribution=1-rnd
  end function std_uniform_distribution

  function rng(min, max)
    real(kind(1.d0)), intent(in) :: min, max
    real(kind(1.d0)) :: rng
    rng=min+std_uniform_distribution()*(max-min)
  end function rng
end module random
