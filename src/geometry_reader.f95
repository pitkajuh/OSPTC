module geometry_reader
  use material_type
  use cell_type
  use radionuclide_type
  implicit none

contains

  subroutine read_geometry(cell_all, sources)
    class(cells), allocatable, intent(inout) :: cell_all(:)
    integer, allocatable :: sources(:)
    integer :: ii, activity, io, isotope, n_cells, geometry, material1, n_sources, i, j
    real(kind(1.d0)) :: x0, x1, y0, y1, z0, z1
    class(material), pointer :: steel1, nitrogen1, material_temp
    class(radionuclide), pointer :: source, temp_source

    n_sources=0
    i=1
    j=1
    open(newunit=ii, file="geometry.txt", status="old", action="read")

    do
       read(ii, *, iostat=io) n_cells, n_sources
       exit
    end do

    allocate(cell_all(n_cells))
    allocate(sources(n_sources))

    do
       read(ii, *, iostat=io) geometry, x0, x1, y0, y1, z0, z1, material1, isotope, activity
       if(is_iostat_end(io)) exit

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
             allocate(steel :: steel1)
             call steel1%create()
          end if
          material_temp=>steel1
       case(22)
          if(associated(nitrogen1)) then
             allocate(nitrogen :: nitrogen1)
             call nitrogen1%create()
          end if
          material_temp=>nitrogen1
       case default
       end select

       select case(geometry)
       case(1)
          allocate(cell_box_3d::cell_all(i)%cell_array)
          select type(cell_array=>cell_all(i)%cell_array)
          class is(cell_box_3d)

             cell_array%cell_material=>material_temp
             call cell_array%create(x0, x1, y0, y1, z0, z1)
          end select
       case(2)
          allocate(cell_cylinder_truncated_z::cell_all(i)%cell_array)
          select type(cell_array=>cell_all(i)%cell_array)
          class is(cell_cylinder_truncated_z)
             cell_array%cell_material=>material_temp
             call cell_array%create(x0, x1, y0, y1, z0, z1)
          end select
       case default
          print *, "Unknown geometry:", geometry
          error stop
       end select

       if(isotope>0) then
          cell_all(i)%cell_array%source_radionuclide=>temp_source
          sources(j)=i
          j=j+1
       end if

       i=i+1

    end do

    close(ii)
  end subroutine read_geometry

end module geometry_reader
