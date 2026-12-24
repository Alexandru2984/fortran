!> Command-line renderer: render SCENARIO FIELD HOURS WIDTH OUT.png|OUT.gif [ro]
program render
  use kinds
  use planet
  use scenarios
  use chart
  use raster
  use imagefile
  implicit none
  type(world), allocatable :: w
  type(canvas) :: c
  type(bytes) :: o
  character(256) :: a(6)
  integer :: lang, k, hours, width, unit, pal(3, 0:255), n
  integer, allocatable :: lut(:), idx(:)
  logical :: ok
  do k = 1, 6
    call get_command_argument(k, a(k))
  end do
  if (a(5) == '') error stop 'usage: render SCENARIO FIELD HOURS WIDTH OUT.png|OUT.gif [ro]'
  lang = merge(LANG_RO, LANG_EN, a(6) == 'ro')
  read (a(3), *) hours; read (a(4), *) width
  call planet_init_module()
  call library_load('data/scenarios.bin', ok)
  if (.not. ok .or. scenario_index(trim(a(1))) == 0) error stop 'unknown scenario or missing library'
  allocate (w)
  call scenario_start(w, scenario_index(trim(a(1))), 20261223_i8)
  if (index(a(5), '.gif') > 0) then
    call bytes_init(o, 1000000)
    do n = 0, hours, 6
      call draw_chart(w, c, width, field_index(trim(a(2))), .true., lang)
      if (n == 0) then
        call make_palette(c, pal)
        allocate (lut(0:32767), idx(c%w * c%h)); lut = -1
        call gif_begin(o, c%w, c%h, pal)
      end if
      call map_colours(c, pal, lut, idx)
      call gif_frame(o, c%w, c%h, idx, 12)
      do k = 1, nint(6 * 3600 / w%b%tick)
        call planet_tick(w)
      end do
    end do
    call gif_end(o)
  else
    do k = 1, nint(hours * 3600 / w%b%tick)
      call planet_tick(w)
    end do
    call draw_chart(w, c, width, field_index(trim(a(2))), .false., lang)
    call png_encode(c, o)
  end if
  open (newunit=unit, file=trim(a(5)), access='stream', form='unformatted', status='replace')
  write (unit) o%b(1:o%n)
  close (unit)
end program render
