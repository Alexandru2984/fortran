!> PNG (deflate with LZ77 and fixed Huffman codes) and animated GIF (LZW) writers.
module imagefile
  use kinds
  use raster
  implicit none
  private

  type, public :: bytes
    integer(int8), allocatable :: b(:)
    integer :: n = 0
    integer(i8) :: acc = 0
    integer :: nbits = 0
  end type bytes

  public :: png_encode, gif_begin, gif_frame, gif_end, bytes_init, make_palette, map_colours

contains

  subroutine bytes_init(o, capacity)
    type(bytes), intent(inout) :: o
    integer, intent(in) :: capacity
    if (allocated(o%b)) deallocate (o%b)
    allocate (o%b(max(64, capacity)))
    o%n = 0; o%acc = 0; o%nbits = 0
  end subroutine bytes_init

  subroutine putb(o, v)
    type(bytes), intent(inout) :: o
    integer, intent(in) :: v
    integer(int8), allocatable :: t(:)
    if (o%n == size(o%b)) then
      allocate (t(2 * size(o%b)))
      t(1:o%n) = o%b
      call move_alloc(t, o%b)
    end if
    o%n = o%n + 1
    o%b(o%n) = int(merge(v - 256, v, v > 127), int8)
  end subroutine putb

  !> Append `count` bits, least significant first.
  subroutine bits(o, v, count)
    type(bytes), intent(inout) :: o
    integer, intent(in) :: v, count
    o%acc = ior(o%acc, shiftl(int(v, i8), o%nbits))
    o%nbits = o%nbits + count
    do while (o%nbits >= 8)
      call putb(o, int(iand(o%acc, 255_i8)))
      o%acc = shiftr(o%acc, 8); o%nbits = o%nbits - 8
    end do
  end subroutine bits

  subroutine flush_bits(o)
    type(bytes), intent(inout) :: o
    if (o%nbits > 0) call putb(o, int(iand(o%acc, 255_i8)))
    o%acc = 0; o%nbits = 0
  end subroutine flush_bits

  subroutine be32(o, v)
    type(bytes), intent(inout) :: o
    integer(i8), intent(in) :: v
    integer :: k
    do k = 24, 0, -8
      call putb(o, int(iand(shiftr(v, k), 255_i8)))
    end do
  end subroutine be32

  ! ---------------------------------------------------------------- PNG

  subroutine png_encode(c, o)
    type(canvas), intent(in) :: c
    type(bytes), intent(inout) :: o
    integer, allocatable :: raw(:)
    integer :: x, y, k, p, stride
    integer :: line(3 * c%w), prev(3 * c%w)
    integer, parameter :: SIGNATURE(8) = [137, 80, 78, 71, 13, 10, 26, 10]
    type(bytes) :: z

    stride = 3 * c%w
    allocate (raw((stride + 1) * c%h))
    prev = 0; p = 0
    do y = 1, c%h
      do x = 1, c%w
        do k = 1, 3
          line(3 * (x - 1) + k) = min(255, max(0, nint(c%px(k, x, y))))
        end do
      end do
      raw(p + 1) = 2                                      ! filter "up"
      raw(p + 2:p + 1 + stride) = iand(line - prev + 256, 255)
      p = p + stride + 1; prev = line
    end do
    call bytes_init(z, size(raw) / 6)
    call zlib(raw, z)

    call bytes_init(o, z%n + 128)
    do k = 1, 8
      call putb(o, SIGNATURE(k))
    end do
    call chunk_header()
    call chunk('IDAT', z%b(1:z%n))
    call chunk('IEND', z%b(1:0))

  contains

    subroutine chunk_header()
      type(bytes) :: h
      call bytes_init(h, 32)
      call be32(h, int(c%w, i8)); call be32(h, int(c%h, i8))
      call putb(h, 8); call putb(h, 2); call putb(h, 0); call putb(h, 0); call putb(h, 0)
      call chunk('IHDR', h%b(1:h%n))
    end subroutine chunk_header

    subroutine chunk(name, d)
      character(4), intent(in) :: name
      integer(int8), intent(in) :: d(:)
      integer :: k, s
      call be32(o, int(size(d), i8))
      s = o%n
      do k = 1, 4
        call putb(o, iachar(name(k:k)))
      end do
      do k = 1, size(d)
        call putb(o, iand(int(d(k)), 255))
      end do
      call be32(o, crc32(o%b(s + 1:o%n)))
    end subroutine chunk
  end subroutine png_encode

  pure integer(i8) function crc32(d) result(c)
    integer(int8), intent(in) :: d(:)
    integer(i8), parameter :: POLY = int(z'EDB88320', i8)
    integer(i8) :: table(0:255), t
    integer :: k, b
    do k = 0, 255
      t = k
      do b = 1, 8
        t = merge(ieor(shiftr(t, 1), POLY), shiftr(t, 1), btest(t, 0))
      end do
      table(k) = t
    end do
    c = int(z'FFFFFFFF', i8)
    do k = 1, size(d)
      c = ieor(table(int(iand(ieor(c, int(d(k), i8)), 255_i8))), shiftr(c, 8))
    end do
    c = ieor(c, int(z'FFFFFFFF', i8))
  end function crc32

  !> zlib stream: one deflate block with fixed Huffman codes, hash-chained matches.
  subroutine zlib(d, o)
    integer, intent(in) :: d(:)
    type(bytes), intent(inout) :: o
    integer, parameter :: HBITS = 15, WINDOW = 32768, MAXCHAIN = 12
    integer, allocatable :: head(:), prev(:)
    integer :: i, n, h, cand, len, best, dist, chain, k, lim
    integer(i8) :: s1, s2

    allocate (head(0:2**HBITS - 1), prev(0:WINDOW - 1))
    head = 0; prev = 0
    n = size(d)
    call putb(o, 120); call putb(o, 1)
    call bits(o, 1, 1); call bits(o, 1, 2)
    i = 1
    do while (i <= n)
      best = 0; dist = 0
      if (i + 2 <= n) then
        h = hash(d(i), d(i + 1), d(i + 2))
        cand = head(h); chain = 0; lim = min(258, n - i + 1)
        do while (cand > 0 .and. i - cand <= WINDOW - 1 .and. chain < MAXCHAIN)
          len = 0
          do while (len < lim)
            if (d(cand + len) /= d(i + len)) exit
            len = len + 1
          end do
          if (len > best) then
            best = len; dist = i - cand
            if (len == lim) exit
          end if
          k = prev(iand(cand, WINDOW - 1))
          if (k >= cand) exit
          cand = k; chain = chain + 1
        end do
        prev(iand(i, WINDOW - 1)) = head(h); head(h) = i
      end if
      if (best >= 3) then
        call put_length(o, best); call put_distance(o, dist)
        do k = i + 1, min(i + best - 1, n - 2)
          h = hash(d(k), d(k + 1), d(k + 2))
          prev(iand(k, WINDOW - 1)) = head(h); head(h) = k
        end do
        i = i + best
      else
        call put_symbol(o, d(i))
        i = i + 1
      end if
    end do
    call put_symbol(o, 256)
    call flush_bits(o)
    s1 = 1; s2 = 0
    do i = 1, n
      s1 = s1 + d(i); s2 = s2 + s1
      if (mod(i, 2048) == 0) then
        s1 = mod(s1, 65521_i8); s2 = mod(s2, 65521_i8)
      end if
    end do
    call be32(o, ior(shiftl(mod(s2, 65521_i8), 16), mod(s1, 65521_i8)))

  contains
    pure integer function hash(a, b, c)
      integer, intent(in) :: a, b, c
      hash = iand(ieor(ieor(ishft(a, 10), ishft(b, 5)), c), 2**HBITS - 1)
    end function hash
  end subroutine zlib

  pure integer function reversed(v, n) result(r)
    integer, intent(in) :: v, n
    integer :: k
    r = 0
    do k = 0, n - 1
      if (btest(v, k)) r = ibset(r, n - 1 - k)
    end do
  end function reversed

  subroutine put_symbol(o, s)
    type(bytes), intent(inout) :: o
    integer, intent(in) :: s
    if (s < 144) then
      call bits(o, reversed(48 + s, 8), 8)
    else if (s < 256) then
      call bits(o, reversed(400 + s - 144, 9), 9)
    else if (s < 280) then
      call bits(o, reversed(s - 256, 7), 7)
    else
      call bits(o, reversed(192 + s - 280, 8), 8)
    end if
  end subroutine put_symbol

  subroutine put_length(o, l)
    type(bytes), intent(inout) :: o
    integer, intent(in) :: l
    integer, parameter :: BASE(29) = [3, 4, 5, 6, 7, 8, 9, 10, 11, 13, 15, 17, 19, 23, 27, 31, 35, 43, 51, 59, 67, 83, &
                                      99, 115, 131, 163, 195, 227, 258]
    integer, parameter :: EXTRA(29) = [0, 0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 2, 2, 2, 2, 3, 3, 3, 3, 4, 4, 4, 4, 5, 5, 5, 5, 0]
    integer :: k
    k = 29
    do while (BASE(k) > l)
      k = k - 1
    end do
    call put_symbol(o, 256 + k)
    if (EXTRA(k) > 0) call bits(o, l - BASE(k), EXTRA(k))
  end subroutine put_length

  subroutine put_distance(o, d)
    type(bytes), intent(inout) :: o
    integer, intent(in) :: d
    integer, parameter :: BASE(30) = [1, 2, 3, 4, 5, 7, 9, 13, 17, 25, 33, 49, 65, 97, 129, 193, 257, 385, 513, 769, 1025, &
                                      1537, 2049, 3073, 4097, 6145, 8193, 12289, 16385, 24577]
    integer :: k
    k = 30
    do while (BASE(k) > d)
      k = k - 1
    end do
    call bits(o, reversed(k - 1, 5), 5)
    if (k > 4) call bits(o, d - BASE(k), (k - 3) / 2)
  end subroutine put_distance

  ! ---------------------------------------------------------------- GIF

  !> The 255 most common colours of a picture, on a 5 bits per channel grid.
  subroutine make_palette(c, pal)
    type(canvas), intent(in) :: c
    integer, intent(out) :: pal(3, 0:255)
    integer, allocatable :: cnt(:)
    integer :: x, y, k, q(3), b
    allocate (cnt(0:32767))
    cnt = 0; pal = 0
    do y = 1, c%h
      do x = 1, c%w
        q = min(31, max(0, int(c%px(:, x, y)) / 8))
        b = q(1) * 1024 + q(2) * 32 + q(3)
        cnt(b) = cnt(b) + 1
      end do
    end do
    do k = 0, 255
      b = maxloc(cnt, 1) - 1
      if (cnt(b) == 0) exit
      pal(:, k) = min(255, [b / 1024, mod(b / 32, 32), mod(b, 32)] * 8 + 4)
      cnt(b) = 0
    end do
  end subroutine make_palette

  subroutine map_colours(c, pal, lut, idx)
    type(canvas), intent(in) :: c
    integer, intent(in) :: pal(3, 0:255)
    integer, intent(inout) :: lut(0:32767)          !< cache, start with -1
    integer, intent(out) :: idx(c%w * c%h)
    integer :: x, y, q(3), b
    do y = 1, c%h
      do x = 1, c%w
        q = min(31, max(0, int(c%px(:, x, y)) / 8))
        b = q(1) * 1024 + q(2) * 32 + q(3)
        if (lut(b) < 0) lut(b) = minloc((pal(1, :) - 8 * q(1) - 4)**2 + (pal(2, :) - 8 * q(2) - 4)**2 &
                                        + (pal(3, :) - 8 * q(3) - 4)**2, 1) - 1
        idx((y - 1) * c%w + x) = lut(b)
      end do
    end do
  end subroutine map_colours

  subroutine puts(o, t)
    type(bytes), intent(inout) :: o
    character(*), intent(in) :: t
    integer :: k
    do k = 1, len(t)
      call putb(o, iachar(t(k:k)))
    end do
  end subroutine puts

  subroutine le16(o, v)
    type(bytes), intent(inout) :: o
    integer, intent(in) :: v
    call putb(o, iand(v, 255)); call putb(o, iand(v / 256, 255))
  end subroutine le16

  subroutine gif_begin(o, w, h, pal)
    type(bytes), intent(inout) :: o
    integer, intent(in) :: w, h, pal(3, 0:255)
    integer :: k, m
    call puts(o, 'GIF89a'); call le16(o, w); call le16(o, h)
    call putb(o, 247); call putb(o, 0); call putb(o, 0)
    do k = 0, 255
      do m = 1, 3
        call putb(o, pal(m, k))
      end do
    end do
    call putb(o, 33); call putb(o, 255); call putb(o, 11)
    call puts(o, 'NETSCAPE2.0'); call putb(o, 3); call putb(o, 1); call le16(o, 0); call putb(o, 0)
  end subroutine gif_begin

  subroutine gif_frame(o, w, h, idx, centis)
    type(bytes), intent(inout) :: o
    integer, intent(in) :: w, h, idx(:), centis
    integer, parameter :: HS = 9973
    integer, allocatable :: hkey(:), hval(:)
    type(bytes) :: z
    integer :: k, code, nxt, width, key, slot, n

    call putb(o, 33); call putb(o, 249); call putb(o, 4); call putb(o, 4); call le16(o, centis)
    call putb(o, 0); call putb(o, 0)
    call putb(o, 44); call le16(o, 0); call le16(o, 0); call le16(o, w); call le16(o, h); call putb(o, 0)
    call putb(o, 8)
    allocate (hkey(0:HS - 1), hval(0:HS - 1))
    call bytes_init(z, w * h / 2)
    hkey = -1; nxt = 258; width = 9
    call bits(z, 256, 9)
    code = idx(1)
    do k = 2, w * h
      key = code * 256 + idx(k)
      slot = modulo(key, HS)
      do while (hkey(slot) >= 0 .and. hkey(slot) /= key)
        slot = merge(0, slot + 1, slot == HS - 1)
      end do
      if (hkey(slot) == key) then
        code = hval(slot)
        cycle
      end if
      call bits(z, code, width)
      if (nxt < 4096) then
        hkey(slot) = key; hval(slot) = nxt
        if (nxt == 2**width) width = width + 1
        nxt = nxt + 1
      else
        call bits(z, 256, width)
        hkey = -1; nxt = 258; width = 9
      end if
      code = idx(k)
    end do
    call bits(z, code, width)
    call bits(z, 257, width)
    call flush_bits(z)
    k = 0
    do while (k < z%n)
      n = min(255, z%n - k)
      call putb(o, n)
      do slot = 1, n
        call putb(o, iand(int(z%b(k + slot)), 255))
      end do
      k = k + n
    end do
    call putb(o, 0)
  end subroutine gif_frame

  subroutine gif_end(o)
    type(bytes), intent(inout) :: o
    call putb(o, 59)
  end subroutine gif_end

end module imagefile
