module geometry_reader
  use material_type
  use cell_type
  use radionuclide_type
  implicit none

contains

  subroutine read_geometry(cell_all)
    class(cells), allocatable, intent(inout) :: cell_all(:)
    integer :: ii, activity, io, isotope, n, geometry, material1
    real(kind(1.d0)) :: x0, x1, y0, y1, z0, z1
    class(material), pointer :: steel1, nitrogen1, material_temp
    class(radionuclide), pointer :: source, temp_source


    open(newunit=ii, file="geometry.txt", status="old", action="read")

    do
       read(ii, *, iostat=io) n
       exit
    end do

    print *, n

    allocate(cell_all(n))

    do
       read(ii, *, iostat=io) geometry, x0, x1, y0, y1, z0, z1, material1, isotope, activity
       if(is_iostat_end(io)) exit
       print *, geometry, x0, x1, y0, y1, z0, z1, material1, isotope, activity

       select case(isotope)
       case(27060)
          if(associated(source)) then
             temp_source=>source
          else
             allocate(co_60 :: source)
             source%activity=activity
          end if
       case default
       end select

       select case(material1)
       case(11)
          if(associated(steel1)) then
             material_temp=>steel1
          else
             allocate(steel :: steel1)
             call steel1%create()
          end if
       case(22)
          if(associated(nitrogen1)) then
             material_temp=>nitrogen1
          else
             allocate(nitrogen :: nitrogen1)
             call nitrogen1%create()
          end if
       case default
       end select

       select case(geometry)
       case(1)
          print *, "3D box"
          allocate(cell_box_3d::cell_all(1)%cell_array)
          select type(cell_array=>cell_all(1)%cell_array)
          class is(cell_box_3d)
             cell_array%cell_material=>material_temp
             call cell_array%create(x0, x1, y0, y1, z0, z1)
          end select
       case(2)
          print *, "z cylinder"
          allocate(cell_cylinder_truncated_z::cell_all(2)%cell_array)
          select type(cell_array=>cell_all(2)%cell_array)
          class is(cell_cylinder_truncated_z)
             cell_array%cell_material=>material_temp
             call cell_array%create(x0, x1, y0, y1, z0, z1)
          end select
       case default
          print *, "Unknown geometry:", geometry

       end select

       ! isotope=""
       ! activity=0
       ! material=""
    end do

    close(ii)
  end subroutine read_geometry

  ! subroutine post_process_results(directory, time_end, x0, x1, y0, y1, z0, z1)
  !   character(len=23), intent(in) :: directory
  !   integer, intent(in) :: time_end
  !   real(kind(1.d0)), intent(in) :: x0, x1, y0, y1, z0, z1
  !   real(kind(1.d0)), allocatable, dimension(:, :, :) :: grid
  !   character(len=32) :: temporary, file_name
  !   integer :: i, n, j, a, k
  !   real(kind(1.d0)) :: dx, dy, dz, x, y, z
  !   n=1000
  !   dx=(x1-x0)/n
  !   dy=(y1-y0)/n
  !   dz=(z1-z0)/n

  !   allocate(grid(n, n, n))
  !   grid=0.0_8

  !   do i=1, time_end
  !      write(temporary, '(I0)') i
  !      temporary=trim(temporary)
  !      file_name=trim(directory//temporary)
  !      call read_file(file_name, grid, dx, dy, dz, x0, y0, z0)
  !      exit
  !   end do

  !   open(newunit=a, file=directory//"result")

  !   do i=1, n
  !      do j=1, n
  !         do k=1, n
  !            x=coordinate_inverse_transform(i, dx, x0)
  !            y=coordinate_inverse_transform(j, dy, y0)
  !            z=coordinate_inverse_transform(k, dz, z0)
  !            if(grid(i, j, k)>0) then
  !               ! print *, i, j, k, x, y, z, grid(i, j, k)*3600
  !               write(a, '(F0.7,",",F0.7,",",F0.7,",",G0)') x, y, z, grid(i, j, k)*3600
  !            end if

  !         end do
  !      end do
  !   end do

  !   close(a)

  !   deallocate(grid)
  ! end subroutine post_process_results

end module geometry_reader
