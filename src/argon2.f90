! Argon2id with one lane: a key from a password, in a way that needs much memory and so gains little from special hardware.
! Sources: RFC 9106 (Argon2), RFC 7693 (BLAKE2b).
module argon2
  use, intrinsic :: iso_fortran_env, only: int64
  use byte_numbers, only: number_at, put_number
  use processor_ffi, only: can_seal, mix_words
  implicit none
  private
  public :: derive_key

  integer, parameter :: words = 128                  ! 8 bytes each, in a block of the memory
  integer(int64), parameter :: start(8) = [ &        ! as of SHA-512
    7640891576956012808_int64, -4942790177534073029_int64, 4354685564936845355_int64, -6534734903238641935_int64, &
    5840696475078001361_int64, -7276294671716946913_int64, 2270897969802886507_int64, 6620516959819538809_int64]
  integer, parameter :: order(160) = [ &             ! of the words of the message, 16 for each of 10 rounds
    0, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 14, 10, 4, 8, 9, 15, 13, 6, 1, 12, 0, 2, 11, 7, 5, 3, &
    11, 8, 12, 0, 5, 2, 15, 13, 10, 14, 3, 6, 7, 1, 9, 4, 7, 9, 3, 1, 13, 12, 11, 14, 2, 6, 5, 10, 4, 0, 15, 8, &
    9, 0, 5, 7, 2, 4, 10, 15, 14, 1, 11, 12, 6, 8, 3, 13, 2, 12, 6, 10, 0, 11, 8, 3, 4, 13, 7, 5, 15, 14, 1, 9, &
    12, 5, 1, 15, 14, 13, 4, 10, 0, 7, 6, 3, 9, 2, 8, 11, 13, 11, 7, 14, 12, 1, 3, 9, 5, 0, 15, 4, 8, 6, 2, 10, &
    6, 15, 14, 9, 11, 3, 0, 8, 12, 2, 13, 7, 1, 4, 10, 5, 10, 2, 8, 4, 7, 6, 1, 5, 15, 11, 9, 14, 3, 12, 13, 0]
  integer, parameter :: mixed(32) = [ &              ! columns, then diagonals
    1, 5, 9, 13, 2, 6, 10, 14, 3, 7, 11, 15, 4, 8, 12, 16, 1, 6, 11, 16, 2, 7, 12, 13, 3, 8, 9, 14, 4, 5, 10, 15]
  integer(int64), parameter :: half = 4294967295_int64

contains

  function plus(a, b) result(r)        ! modulo 2**64, in halves, as no sum may overflow in Fortran
    integer(int64), intent(in) :: a, b
    integer(int64) :: r, low
    low = iand(a, half) + iand(b, half)
    r = ishft(a, -32) + ishft(b, -32) + ishft(low, -32)
    r = ior(ishft(r, 32), iand(low, half))
  end function plus

  function product_of(a, b) result(r)  ! of the lower halves, modulo 2**64
    integer(int64), intent(in) :: a, b
    integer(int64) :: r, first, second
    integer(int64), parameter :: low = 65535_int64
    first = iand(a, half)
    second = iand(b, half)
    r = ishft(first*ishft(second, -16), 16)          ! the first factor has 32 bits, the second 16: no overflow
    r = plus(r, first*iand(second, low))
  end function product_of

  function turned(x, n) result(r)      ! to the right
    integer(int64), intent(in) :: x
    integer, intent(in) :: n
    integer(int64) :: r
    r = ior(ishft(x, -n), ishft(x, 64 - n))
  end function turned

  ! ------ BLAKE2b

  subroutine mix(v, m, last, count)    ! h in v(17:24) with the message m(1:16)
    integer(int64), intent(inout) :: v(:)
    integer(int64), intent(in) :: m(:), count
    logical, intent(in) :: last
    integer :: i, r, k, a, b, c, d
    do i = 1, 8
      v(i) = v(16 + i)
      v(8 + i) = start(i)
    end do
    v(13) = ieor(v(13), count)
    if (last) v(15) = ieor(v(15), -1_int64)
    do r = 0, 11
      k = 16*mod(r, 10)
      do i = 0, 7
        a = mixed(4*i + 1)
        b = mixed(4*i + 2)
        c = mixed(4*i + 3)
        d = mixed(4*i + 4)
        v(a) = plus(plus(v(a), v(b)), m(order(k + 2*i + 1) + 1))
        v(d) = turned(ieor(v(d), v(a)), 32)
        v(c) = plus(v(c), v(d))
        v(b) = turned(ieor(v(b), v(c)), 24)
        v(a) = plus(plus(v(a), v(b)), m(order(k + 2*i + 2) + 1))
        v(d) = turned(ieor(v(d), v(a)), 16)
        v(c) = plus(v(c), v(d))
        v(b) = turned(ieor(v(b), v(c)), 63)
      end do
    end do
    do i = 1, 8
      v(16 + i) = ieor(v(16 + i), ieor(v(i), v(8 + i)))
    end do
  end subroutine mix

  subroutine blake(message, length, digest, digest_length)       ! at most 64 bytes, without a key
    character(len=1), intent(in) :: message(:)
    integer, intent(in) :: length, digest_length
    character(len=1), intent(inout) :: digest(:)
    character(len=1) :: b(128), all(64)
    integer(int64) :: v(24), m(16)
    integer :: i, done, now
    do i = 1, 8
      v(16 + i) = start(i)
    end do
    v(17) = ieor(v(17), int(16842752 + digest_length, int64))
    done = 0
    do
      now = min(128, length - done)
      do i = 1, 128
        b(i) = achar(0)
        if (i <= now) b(i) = message(done + i)
      end do
      do i = 1, 16
        m(i) = number_at(b, 8*i - 7)
      end do
      done = done + now
      call mix(v, m, done == length, int(done, int64))
      if (done == length) exit
    end do
    do i = 1, 8
      call put_number(all, 8*i - 7, v(16 + i))
    end do
    do i = 1, digest_length
      digest(i) = all(i)
    end do
  end subroutine blake

  subroutine long_blake(message, length, digest, digest_length)  ! H' of RFC 9106. message has 4 free bytes at its start
    character(len=1), intent(inout) :: message(:)
    integer, intent(in) :: length, digest_length
    character(len=1), intent(inout) :: digest(:)
    character(len=1) :: part(64)
    integer :: i, done
    call put_four(message, 1, digest_length)
    if (digest_length <= 64) then
      call blake(message, length + 4, digest, digest_length)
      return
    end if
    call blake(message, length + 4, part, 64)
    done = 0
    do while (digest_length - done > 64)
      do i = 1, 32
        digest(done + i) = part(i)
      end do
      done = done + 32
      call blake(part, 64, part, min(64, digest_length - done))
    end do
    do i = 1, digest_length - done
      digest(done + i) = part(i)
    end do
  end subroutine long_blake

  subroutine put_four(b, at, n)
    character(len=1), intent(inout) :: b(:)
    integer, intent(in) :: at, n
    integer :: i
    do i = 0, 3
      b(at + i) = achar(iand(ishft(n, -8*i), 255))
    end do
  end subroutine put_four

  ! ------ Memory. Block n has the words n*128 + 1 to n*128 + 128

  subroutine half_mix(r, a, b, c, d)
    integer(int64), intent(inout) :: r(:)
    integer, intent(in) :: a, b, c, d
    integer(int64) :: x
    x = product_of(r(a), r(b))
    r(a) = plus(plus(r(a), r(b)), plus(x, x))
    r(d) = turned(ieor(r(d), r(a)), 32)
    x = product_of(r(c), r(d))
    r(c) = plus(plus(r(c), r(d)), plus(x, x))
    r(b) = turned(ieor(r(b), r(c)), 24)
    x = product_of(r(a), r(b))
    r(a) = plus(plus(r(a), r(b)), plus(x, x))
    r(d) = turned(ieor(r(d), r(a)), 16)
    x = product_of(r(c), r(d))
    r(c) = plus(plus(r(c), r(d)), plus(x, x))
    r(b) = turned(ieor(r(b), r(c)), 63)
  end subroutine half_mix

  subroutine permute(r, first, step)   ! 16 words of 8 bytes: pairs at the distance step
    integer(int64), intent(inout) :: r(:)
    integer, intent(in) :: first, step
    integer :: p(16), i
    do i = 0, 7
      p(2*i + 1) = first + i*step
      p(2*i + 2) = first + i*step + 1
    end do
    do i = 0, 7
      call half_mix(r, p(mixed(4*i + 1)), p(mixed(4*i + 2)), p(mixed(4*i + 3)), p(mixed(4*i + 4)))
    end do
  end subroutine permute

  subroutine fill_block(m, before, other, goal, is_added)        ! numbers of blocks
    integer(int64), intent(inout) :: m(:)
    integer, intent(in) :: before, other, goal
    logical, intent(in) :: is_added
    integer(int64) :: r(128), z(128)
    integer :: i
    do i = 1, words
      r(i) = ieor(m(before*words + i), m(other*words + i))
      z(i) = r(i)
    end do
    if (can_seal() == 1) then
      call mix_words(z)
    else
      do i = 0, 7
        call permute(z, 16*i + 1, 2)
      end do
      do i = 0, 7
        call permute(z, 2*i + 1, 16)
      end do
    end if
    do i = 1, words
      r(i) = ieor(r(i), z(i))
      if (is_added) r(i) = ieor(r(i), m(goal*words + i))
      m(goal*words + i) = r(i)
    end do
  end subroutine fill_block

  ! 32 bytes of key. m gives the memory: 128 numbers for each KiB and 384 more. blocks is a multiple of 4, at least 8
  subroutine derive_key(password, length, salt, passes, blocks, m, key)
    character(len=1), intent(in) :: password(:), salt(:)
    integer, intent(in) :: length, passes, blocks
    integer(int64), intent(inout) :: m(:)
    character(len=1), intent(inout) :: key(:)
    character(len=1) :: b(1100)
    integer :: i, at, pass, slice, n, quarter, before, other, address, input, zero
    integer(int64) :: random
    quarter = blocks/4
    address = blocks                   ! three more blocks for the first half pass, which does not depend on the password
    input = blocks + 1
    zero = blocks + 2
    call put_four(b, 1, 1)             ! lanes
    call put_four(b, 5, 32)
    call put_four(b, 9, blocks)
    call put_four(b, 13, passes)
    call put_four(b, 17, 19)           ! version
    call put_four(b, 21, 2)            ! Argon2id
    call put_four(b, 25, length)
    do i = 1, length
      b(28 + i) = password(i)
    end do
    at = 28 + length
    call put_four(b, at + 1, size(salt))
    do i = 1, size(salt)
      b(at + 4 + i) = salt(i)
    end do
    at = at + 4 + size(salt)
    call put_four(b, at + 1, 0)        ! no secret and no further data
    call put_four(b, at + 5, 0)
    call blake(b, at + 8, b(9:72), 64)
    do n = 0, 1
      call first_block(b, n, m)
    end do
    do i = 1, words
      m(zero*words + i) = 0
      m(input*words + i) = 0
    end do
    do pass = 0, passes - 1
      do slice = 0, 3
        m(input*words + 1) = pass
        m(input*words + 3) = slice
        m(input*words + 4) = blocks
        m(input*words + 5) = passes
        m(input*words + 6) = 2
        m(input*words + 7) = 0
        do i = 0, quarter - 1
          n = slice*quarter + i
          if (pass == 0 .and. slice < 2 .and. (mod(i, words) == 0)) call next_addresses(m, zero, input, address)
          if (pass == 0 .and. n < 2) cycle
          before = mod(n + blocks - 1, blocks)
          random = m(before*words + 1)
          if (pass == 0 .and. slice < 2) random = m(address*words + mod(i, words) + 1)
          other = chosen(random, pass, slice, i, n, quarter, blocks)
          call fill_block(m, before, other, n, pass > 0)
        end do
      end do
    end do
    do i = 1, words
      call put_number(b, 8*i - 3, m((blocks - 1)*words + i))
    end do
    call long_blake(b, 1024, key, 32)
    do i = 1, words*(blocks + 3)       ! it says much about the password
      m(i) = 0
    end do
  end subroutine derive_key

  subroutine first_block(b, n, m)      ! the hash of all arguments stands in b(9:72)
    character(len=1), intent(inout) :: b(:)
    integer, intent(in) :: n
    integer(int64), intent(inout) :: m(:)
    character(len=1) :: message(80), block(1024)
    integer :: i
    do i = 1, 64
      message(4 + i) = b(8 + i)
    end do
    call put_four(message, 69, n)
    call put_four(message, 73, 0)      ! lane
    call long_blake(message, 72, block, 1024)
    do i = 1, words
      m(n*words + i) = number_at(block, 8*i - 7)
    end do
  end subroutine first_block

  subroutine next_addresses(m, zero, input, address)
    integer(int64), intent(inout) :: m(:)
    integer, intent(in) :: zero, input, address
    m(input*words + 7) = m(input*words + 7) + 1
    call fill_block(m, zero, input, address, .false.)
    call fill_block(m, zero, address, address, .false.)
  end subroutine next_addresses

  function chosen(random, pass, slice, i, n, quarter, blocks) result(r)              ! number of the block to mix in
    integer(int64), intent(in) :: random
    integer, intent(in) :: pass, slice, i, n, quarter, blocks
    integer :: r, area, from
    integer(int64) :: x
    area = n - 1                       ! all before, without the last one
    from = 0
    if (pass > 0) then
      area = blocks - quarter + i - 1
      from = mod((slice + 1)*quarter, blocks)
    end if
    x = iand(random, half)
    x = ishft(product_of(x, x), -32)
    x = ishft(product_of(int(area, int64), x), -32)
    r = mod(from + area - 1 - int(x), blocks)
  end function chosen
end module argon2
