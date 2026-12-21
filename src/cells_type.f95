module cells_type
  use cell_type
  implicit none

  type :: cells
     class(cell), allocatable :: cell_array

   contains
     final :: destructor

  end type cells

contains

  subroutine destructor(this)
    type(cells), intent(inout) :: this

    if(associated(this%cell_array%cell_material)) then
       deallocate(this%cell_array%cell_material%mu)
       deallocate(this%cell_array%cell_material)
       deallocate(this%cell_array%cell_material%endf)
    end if

    if(associated(this%cell_array%source_radionuclide)) then
       deallocate(this%cell_array%source_radionuclide)
    end if

  end subroutine destructor

  function cell_search(cell_list, n, mfp) result(cell_index)
    class(cells), intent(inout), allocatable :: cell_list(:)
    type(coordinate), intent(in) :: mfp
    integer, intent(in) :: n
    integer :: i, cell_index
    logical :: cell_hit
    cell_index=0

    do i=1, n
       cell_hit=cell_list(i)%cell_array%cell_test(mfp)

       if(cell_hit .eqv. .true.) then
          cell_index=i
          exit
       end if
    end do
  end function cell_search

end module cells_type
