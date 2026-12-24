!> A bounded text builder with just enough JSON. Numbers are formatted by hand: Fortran
!> edit descriptors print asterisks on overflow, which would corrupt a document.
module textbuf
  use kinds
  implicit none
  private

  type, public :: text
    character(:), allocatable :: s
    integer :: n = 0
    logical :: overflow = .false.
  contains
    procedure :: reset
    procedure :: put
    procedure :: int => put_int
    procedure :: num => put_num
    procedure :: key
    procedure :: kv_int, kv_num, kv_str
    procedure :: nums => put_nums
    procedure :: raw32, raw_i16, raw_i8
    procedure :: view
  end type text

  public :: say

contains

  !> The same words in the language wanted.
  !>
  !> Functions here never return `character(:), allocatable`. gfortran keeps the length of such a
  !> result in a static variable of the caller, which all threads share: two requests at the same
  !> moment could mix up their lengths and read or write past the text.
  pure function say(lang, en, ro) result(s)
    integer, intent(in) :: lang
    character(*), intent(in) :: en, ro
    character(merge(len(ro), len(en), lang == LANG_RO)) :: s
    if (lang == LANG_RO) then
      s = ro
    else
      s = en
    end if
  end function say

  subroutine reset(t, capacity)
    class(text), intent(inout) :: t
    integer, intent(in) :: capacity
    if (allocated(t%s)) then
      if (len(t%s) < capacity) deallocate (t%s)
    end if
    if (.not. allocated(t%s)) allocate (character(capacity) :: t%s)
    t%n = 0; t%overflow = .false.
  end subroutine reset

  subroutine put(t, a)
    class(text), intent(inout) :: t
    character(*), intent(in) :: a
    if (t%n + len(a) > len(t%s)) then
      t%overflow = .true.
      return
    end if
    t%s(t%n + 1:t%n + len(a)) = a
    t%n = t%n + len(a)
  end subroutine put

  subroutine put_int(t, i)
    class(text), intent(inout) :: t
    integer, intent(in) :: i
    character(12) :: b
    write (b, '(i0)') i
    call t%put(trim(b))
  end subroutine put_int

  !> Fixed-point number with up to 6 decimals; `null` for anything not finite.
  subroutine put_num(t, x, decimals)
    class(text), intent(inout) :: t
    real(dp), intent(in) :: x
    integer, intent(in) :: decimals
    integer(i8) :: v, whole, frac, p
    character(24) :: a
    character(8) :: f
    integer :: d
    if (.not. abs(x) < 1.0e11_dp) then
      call t%put('null')
      return
    end if
    d = min(6, max(0, decimals))
    p = 10_i8**d
    v = nint(abs(x) * real(p, dp), i8)
    whole = v / p; frac = mod(v, p)
    if (x < 0.0_dp .and. v > 0) call t%put('-')
    write (a, '(i0)') whole
    call t%put(trim(a))
    if (d > 0) then
      write (f, '(i0)') frac
      call t%put('.' // repeat('0', d - len_trim(f)) // trim(f))
    end if
  end subroutine put_num

  subroutine key(t, name)
    class(text), intent(inout) :: t
    character(*), intent(in) :: name
    if (t%n > 0) then
      if (t%s(t%n:t%n) /= '{' .and. t%s(t%n:t%n) /= '[' .and. t%s(t%n:t%n) /= ',') call t%put(',')
    end if
    call t%put('"' // name // '":')
  end subroutine key

  subroutine kv_int(t, name, i)
    class(text), intent(inout) :: t
    character(*), intent(in) :: name
    integer, intent(in) :: i
    call t%key(name); call t%int(i)
  end subroutine kv_int

  subroutine kv_num(t, name, x, d)
    class(text), intent(inout) :: t
    character(*), intent(in) :: name
    real(dp), intent(in) :: x
    integer, intent(in) :: d
    call t%key(name); call t%num(x, d)
  end subroutine kv_num

  !> String value. Only trusted text reaches this, but escape it all the same.
  subroutine kv_str(t, name, v)
    class(text), intent(inout) :: t
    character(*), intent(in) :: name, v
    integer :: k
    call t%key(name); call t%put('"')
    do k = 1, len_trim(v)
      select case (v(k:k))
      case ('"', '\'); call t%put('\' // v(k:k))
      case (' ':'!', '#':'[', ']':'~'); call t%put(v(k:k))
      case default                                       ! bytes of a longer UTF-8 character
        if (ichar(v(k:k)) >= 128) then
          call t%put(v(k:k))
        else
          call t%put(' ')
        end if
      end select
    end do
    call t%put('"')
  end subroutine kv_str

  subroutine put_nums(t, x, d)
    class(text), intent(inout) :: t
    real(dp), intent(in) :: x(:)
    integer, intent(in) :: d
    integer :: k
    call t%put('[')
    do k = 1, size(x)
      if (k > 1) call t%put(',')
      call t%num(x(k), d)
    end do
    call t%put(']')
  end subroutine put_nums

  !> Little-endian binary values (the server only targets little-endian machines).
  subroutine raw32(t, i)
    class(text), intent(inout) :: t
    integer(int32), intent(in) :: i
    character(4) :: b
    b = transfer(i, b)
    call t%put(b)
  end subroutine raw32

  subroutine raw_i16(t, a)
    class(text), intent(inout) :: t
    integer(int16), intent(in) :: a(:, :)
    integer :: j
    character(2 * size(a, 1)) :: row
    do j = 1, size(a, 2)
      row = transfer(a(:, j), row)
      call t%put(row)
    end do
  end subroutine raw_i16

  subroutine raw_i8(t, a)
    class(text), intent(inout) :: t
    integer(int8), intent(in) :: a(:, :)
    integer :: j
    character(size(a, 1)) :: row
    do j = 1, size(a, 2)
      row = transfer(a(:, j), row)
      call t%put(row)
    end do
  end subroutine raw_i8

  function view(t) result(a)
    class(text), intent(in) :: t
    character(t%n) :: a
    a = t%s(1:t%n)
  end function view

end module textbuf
