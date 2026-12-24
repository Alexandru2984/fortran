!> Serves the web client from a directory, for development, tests and small installs.
!> In production nginx does this and the server only sees /api/.
module static
  use kinds
  use textbuf
  implicit none
  private
  integer, parameter :: FILE_MAX = 4000000
  character(256), public :: static_dir = ''
  public :: safe_path, content_type, read_file

contains

  !> Lower-case names below the root only: no dot files, no "..", nothing encoded.
  pure logical function safe_path(p) result(ok)
    character(*), intent(in) :: p
    ok = len_trim(p) > 1 .and. verify(trim(p), 'abcdefghijklmnopqrstuvwxyz0123456789-_./') == 0
    if (.not. ok) return
    ok = p(1:1) == '/' .and. index(p, '/.') == 0 .and. index(p, '..') == 0 .and. index(p, '//') == 0
  end function safe_path

  pure function content_type(p) result(t)
    character(*), intent(in) :: p
    character(:), allocatable :: t
    integer :: k
    k = index(p, '.', back=.true.)
    t = ''
    if (k == 0) return
    select case (trim(p(k:)))
    case ('.html');        t = 'text/html; charset=utf-8'
    case ('.css');         t = 'text/css; charset=utf-8'
    case ('.js');          t = 'text/javascript; charset=utf-8'
    case ('.json');        t = 'application/json'
    case ('.webmanifest'); t = 'application/manifest+json'
    case ('.svg');         t = 'image/svg+xml'
    case ('.png');         t = 'image/png'
    case ('.webp');        t = 'image/webp'
    case ('.jpg');         t = 'image/jpeg'
    case ('.woff2');       t = 'font/woff2'
    case ('.txt');         t = 'text/plain; charset=utf-8'
    case ('.xml');         t = 'application/xml'
    end select
  end function content_type

  subroutine read_file(path, o, ok)
    character(*), intent(in) :: path
    type(text), intent(inout) :: o
    logical, intent(out) :: ok
    integer :: unit, ios, n
    ok = .false.
    open (newunit=unit, file=trim(static_dir) // trim(path), access='stream', form='unformatted', status='old', &
          action='read', iostat=ios)
    if (ios /= 0) return
    inquire (unit=unit, size=n)
    if (n >= 0 .and. n <= FILE_MAX) then
      call o%reset(n)
      if (n > 0) read (unit, iostat=ios) o%s(1:n)
      o%n = n
      ok = ios == 0
    end if
    close (unit, iostat=ios)
  end subroutine read_file

end module static
