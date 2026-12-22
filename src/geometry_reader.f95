module geometry_reader
  use material_type
  use cell_type
  use radionuclide_type
  use cells_type
  use random
  implicit none

contains

  function material_created(materials_ids, id) result(index)
    integer, allocatable, intent(in) :: materials_ids(:)
    integer, intent(in) :: id
    integer :: index
    index=0

    if(allocated(materials_ids)) then
       index=findloc(materials_ids, id, dim=1)
    end if

  end function material_created

  subroutine read_geometry(cell_all, sources, materials_all, seed_value, time_end)
    class(cells), allocatable, intent(inout) :: cell_all(:)
    class(materials), allocatable, target :: materials_all(:)
    integer, allocatable, intent(inout) :: seed_value(:)
    integer, allocatable :: sources(:)
    integer, allocatable :: created_materials(:)
    integer, intent(inout) :: time_end
    integer :: ii, activity, io, isotope, n_cells, geometry, material1, n_sources, i, j, n_materials, k, material_i, seed
    real(kind(1.d0)) :: x0, x1, y0, y1, z0, z1
    class(material), pointer :: material_temp
    class(radionuclide), pointer :: source, temp_source

    n_sources=0
    i=1
    j=1
    k=1
    material_i=0
    seed=0

    open(newunit=ii, file="geometry.txt", status="old", action="read")

    do
       read(ii, *, iostat=io) time_end, seed
       exit
    end do

    if(seed==0) then
       call create_random_seed(seed_value)
    else
       call set_seed(seed_value, seed)
    end if

    do
       read(ii, *, iostat=io) n_cells, n_sources, n_materials
       exit
    end do

    temp_source=>null()
    source=>null()
    allocate(cell_all(n_cells))
    allocate(sources(n_sources))
    allocate(materials_all(n_materials))
    allocate(created_materials(n_materials))
    created_materials=[0]

    do
       read(ii, *, iostat=io) geometry, x0, x1, y0, y1, z0, z1, material1, isotope, activity
       if(is_iostat_end(io)) exit

       select case(isotope)
       case(27060)
          if(.not. associated(source)) then
             allocate(co_60 :: source)
             source%activity=activity
          end if

          temp_source=>source
       case(0)
          ! Do nothing. Value 0 means that the cell is not a radioactive source.
       case default
          print *, "Unknown isotope:", isotope
          error stop
       end select

       select case(material1)
       case(26)
          material_i=material_created(created_materials, 26)

          if(material_i==0) then
             allocate(steel::materials_all(k)%material_array)
             select type(material_array=>materials_all(k)%material_array)
             class is(steel)
                call materials_all(k)%material_array%create()
             end select
             material_temp=>materials_all(k)%material_array
             k=k+1
          else
             material_temp=>materials_all(material_i)%material_array
          end if

       case(7)
          material_i=material_created(created_materials, 7)

          if(material_i==0) then
             allocate(nitrogen::materials_all(k)%material_array)
             select type(material_array=>materials_all(k)%material_array)
             class is(nitrogen)
                call materials_all(k)%material_array%create()
             end select
             material_temp=>materials_all(k)%material_array
             k=k+1
          else
             material_temp=>materials_all(material_i)%material_array
          end if
       case default
          print *, "Unknown material:", material1
          error stop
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
