!> levels LIBRARY OUTPUT: write the starting points of the missions.
program make_levels
  use planet, only: planet_init_module
  use scenarios, only: library_load
  use missions, only: missions_pack
  implicit none
  character(256) :: library, output
  logical :: ok
  call get_command_argument(1, library)
  call get_command_argument(2, output)
  call planet_init_module()
  call library_load(trim(library), ok)
  if (.not. ok) error stop 'cannot read the scenario library'
  call missions_pack(trim(output), ok)
  if (.not. ok) error stop 'cannot write the levels'
end program make_levels
