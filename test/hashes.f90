! SHA-256 for the tests, written from FIPS 180-4. A program with this library supplies its own module of this name.
! Words of 32 bits stand in integers of 64 bits, which are cut to 32 bits after each round.
module hashes
  use, intrinsic :: iso_fortran_env, only: int64
  use machine_ffi, only: can_hash, hash_blocks
  implicit none
  private
  public :: hash_state, start_hash, add_to_hash, end_hash

  integer(int64), parameter :: low = 4294967295_int64
  integer(int64), parameter :: first(8) = [ &          ! section 5.3.3
    1779033703_int64, 3144134277_int64, 1013904242_int64, 2773480762_int64, &
    1359893119_int64, 2600822924_int64, 528734635_int64, 1541459225_int64]
  integer(int64), parameter :: constants(64) = [ &     ! section 4.2.2
    1116352408_int64, 1899447441_int64, 3049323471_int64, 3921009573_int64, 961987163_int64, 1508970993_int64, 2453635748_int64, &
    2870763221_int64, 3624381080_int64, 310598401_int64, 607225278_int64, 1426881987_int64, 1925078388_int64, 2162078206_int64, &
    2614888103_int64, 3248222580_int64, 3835390401_int64, 4022224774_int64, 264347078_int64, 604807628_int64, 770255983_int64, &
    1249150122_int64, 1555081692_int64, 1996064986_int64, 2554220882_int64, 2821834349_int64, 2952996808_int64, 3210313671_int64, &
    3336571891_int64, 3584528711_int64, 113926993_int64, 338241895_int64, 666307205_int64, 773529912_int64, 1294757372_int64, &
    1396182291_int64, 1695183700_int64, 1986661051_int64, 2177026350_int64, 2456956037_int64, 2730485921_int64, 2820302411_int64, &
    3259730800_int64, 3345764771_int64, 3516065817_int64, 3600352804_int64, 4094571909_int64, 275423344_int64, 430227734_int64, &
    506948616_int64, 659060556_int64, 883997877_int64, 958139571_int64, 1322822218_int64, 1537002063_int64, 1747873779_int64, &
    1955562222_int64, 2024104815_int64, 2227730452_int64, 2361852424_int64, 2428436474_int64, 2756734187_int64, 3204031479_int64, &
    3329325298_int64]

  integer :: is_fast = -1              ! 1: the processor has instructions for it, -1: not asked yet

  type :: hash_state
    integer(int64) :: h(8)
    character(len=1) :: rest(64)       ! the block that is not full yet
    integer(int64) :: count            ! bytes so far
  end type hash_state

contains

  function twice(x) result(r)          ! a word behind itself: shifted to the right, its lower half is the rotated word
    integer(int64), intent(in) :: x
    integer(int64) :: r
    r = ior(ishft(x, 32), x)
  end function twice

  subroutine start_hash(x)
    type(hash_state), intent(out) :: x
    integer :: i
    do i = 1, 8
      x%h(i) = first(i)
    end do
    x%count = 0
  end subroutine start_hash

  subroutine add_to_hash(x, bytes)
    type(hash_state), intent(inout) :: x
    character(len=1), intent(in) :: bytes(:)
    integer :: i, length
    i = 1
    do while (i <= size(bytes))
      length = (size(bytes) - i + 1)/64*64
      if (length > 0 .and. iand(x%count, 63_int64) == 0) then
        call add_blocks(x%h, bytes(i:i + length - 1))
        x%count = x%count + length
        i = i + length
      else
        call add_byte(x, ichar(bytes(i)))
        i = i + 1
      end if
    end do
  end subroutine add_to_hash

  subroutine add_byte(x, byte)
    type(hash_state), intent(inout) :: x
    integer, intent(in) :: byte
    integer :: at
    at = int(iand(x%count, 63_int64)) + 1
    x%rest(at) = achar(byte)
    x%count = x%count + 1
    if (at == 64) call add_blocks(x%h, x%rest)
  end subroutine add_byte

  subroutine add_blocks(h, bytes)
    integer(int64), intent(inout) :: h(:)
    character(len=1), intent(in) :: bytes(:)
    integer :: i
    if (is_fast == -1) is_fast = can_hash()
    if (is_fast == 1) then
      call hash_blocks(h, constants, bytes)
      return
    end if
    do i = 1, size(bytes), 64
      call compress(h, bytes(i:i + 63))
    end do
  end subroutine add_blocks

  subroutine end_hash(x, text)         ! 64 hexadecimal digits
    type(hash_state), intent(inout) :: x
    character(len=64), intent(out) :: text
    character(len=16), parameter :: digits = '0123456789abcdef'
    integer(int64) :: bits
    integer :: i, digit
    bits = 8*x%count
    call add_byte(x, 128)
    do while (iand(x%count, 63_int64) /= 56)
      call add_byte(x, 0)
    end do
    do i = 7, 0, -1
      call add_byte(x, int(iand(ishft(bits, -8*i), 255_int64)))
    end do
    do i = 0, 63
      digit = int(iand(ishft(x%h(i/8 + 1), 4*mod(i, 8) - 28), 15_int64)) + 1
      text(i + 1:i + 1) = digits(digit:digit)
    end do
  end subroutine end_hash

  subroutine compress(h, bytes)        ! section 6.2.2
    integer(int64), intent(inout) :: h(:)
    character(len=1), intent(in) :: bytes(:)
    integer(int64) :: w(64), a, b, c, d, e, f, g, last, one, two, x, y
    integer :: t
    do t = 1, 16
      w(t) = 16777216_int64*ichar(bytes(4*t - 3)) + 65536*ichar(bytes(4*t - 2)) + 256*ichar(bytes(4*t - 1)) + ichar(bytes(4*t))
    end do
    do t = 17, 64
      x = twice(w(t - 15))
      y = twice(w(t - 2))
      one = iand(ieor(ieor(ishft(x, -7), ishft(x, -18)), ishft(w(t - 15), -3)), low)
      two = iand(ieor(ieor(ishft(y, -17), ishft(y, -19)), ishft(w(t - 2), -10)), low)
      w(t) = iand(two + w(t - 7) + one + w(t - 16), low)
    end do
    a = h(1)
    b = h(2)
    c = h(3)
    d = h(4)
    e = h(5)
    f = h(6)
    g = h(7)
    last = h(8)
    do t = 1, 64
      x = twice(e)
      y = twice(a)
      one = last + iand(ieor(ieor(ishft(x, -6), ishft(x, -11)), ishft(x, -25)), low) + ieor(iand(e, f), iand(ieor(e, low), g)) &
            + constants(t) + w(t)
      two = iand(ieor(ieor(ishft(y, -2), ishft(y, -13)), ishft(y, -22)), low) + ieor(ieor(iand(a, b), iand(a, c)), iand(b, c))
      last = g
      g = f
      f = e
      e = iand(d + one, low)
      d = c
      c = b
      b = a
      a = iand(one + two, low)
    end do
    h(1) = iand(h(1) + a, low)
    h(2) = iand(h(2) + b, low)
    h(3) = iand(h(3) + c, low)
    h(4) = iand(h(4) + d, low)
    h(5) = iand(h(5) + e, low)
    h(6) = iand(h(6) + f, low)
    h(7) = iand(h(7) + g, low)
    h(8) = iand(h(8) + last, low)
  end subroutine compress
end module hashes
