! AES-256 in Galois/Counter Mode. The processor does it if it has instructions for it, see processor_x86_64.a2.
! Sources: FIPS 197 (AES), NIST SP 800-38D (GCM).
module gcm
  use, intrinsic :: iso_fortran_env, only: int64
  use processor_ffi, only: can_seal, counter_blocks, multiply_blocks
  implicit none
  private
  public :: gcm_key, start_gcm, seal_bytes, open_bytes

  integer, parameter :: rounds = 14

  type :: gcm_key
    character(len=1) :: turn(240)      ! the 15 keys of the rounds
    character(len=1) :: factor(16)     ! for the sum: 0 encrypted
    logical :: is_fast                 ! the processor has the instructions. Asking it costs a virtual machine more than a block
  end type gcm_key

  integer, parameter :: box(256) = [ &
    99, 124, 119, 123, 242, 107, 111, 197, 48, 1, 103, 43, 254, 215, 171, 118, 202, 130, 201, 125, 250, 89, 71, 240, 173, 212, &
    162, 175, 156, 164, 114, 192, 183, 253, 147, 38, 54, 63, 247, 204, 52, 165, 229, 241, 113, 216, 49, 21, 4, 199, 35, 195, 24, &
    150, 5, 154, 7, 18, 128, 226, 235, 39, 178, 117, 9, 131, 44, 26, 27, 110, 90, 160, 82, 59, 214, 179, 41, 227, 47, 132, 83, &
    209, 0, 237, 32, 252, 177, 91, 106, 203, 190, 57, 74, 76, 88, 207, 208, 239, 170, 251, 67, 77, 51, 133, 69, 249, 2, 127, 80, &
    60, 159, 168, 81, 163, 64, 143, 146, 157, 56, 245, 188, 182, 218, 33, 16, 255, 243, 210, 205, 12, 19, 236, 95, 151, 68, 23, &
    196, 167, 126, 61, 100, 93, 25, 115, 96, 129, 79, 220, 34, 42, 144, 136, 70, 238, 184, 20, 222, 94, 11, 219, 224, 50, 58, 10, &
    73, 6, 36, 92, 194, 211, 172, 98, 145, 149, 228, 121, 231, 200, 55, 109, 141, 213, 78, 169, 108, 86, 244, 234, 101, 122, 174, &
    8, 186, 120, 37, 46, 28, 166, 180, 198, 232, 221, 116, 31, 75, 189, 139, 138, 112, 62, 181, 102, 72, 3, 246, 14, 97, 53, 87, &
    185, 134, 193, 29, 158, 225, 248, 152, 17, 105, 217, 142, 148, 155, 30, 135, 233, 206, 85, 40, 223, 140, 161, 137, 13, 191, &
    230, 66, 104, 65, 153, 45, 15, 176, 84, 187, 22]

contains

  function doubled(x) result(r)        ! in the field of AES
    integer, intent(in) :: x
    integer :: r
    r = 2*x
    if (r > 255) r = ieor(r, 283)
  end function doubled

  subroutine start_gcm(k, secret)      ! 32 bytes
    type(gcm_key), intent(inout) :: k
    character(len=1), intent(in) :: secret(:)
    integer :: word(4), i, j, constant, first
    do i = 1, 32
      k%turn(i) = secret(i)
    end do
    constant = 1
    do i = 8, 59                       ! words of 4 bytes
      do j = 1, 4
        word(j) = ichar(k%turn(4*i - 4 + j))
      end do
      if (mod(i, 8) == 0) then
        first = word(1)
        do j = 1, 3
          word(j) = box(word(j + 1) + 1)
        end do
        word(4) = box(first + 1)
        word(1) = ieor(word(1), constant)
        constant = doubled(constant)
      else if (mod(i, 8) == 4) then
        do j = 1, 4
          word(j) = box(word(j) + 1)
        end do
      end if
      do j = 1, 4
        k%turn(4*i + j) = achar(ieor(ichar(k%turn(4*i - 32 + j)), word(j)))
      end do
    end do
    do i = 1, 16
      k%factor(i) = achar(0)
    end do
    k%is_fast = can_seal() == 1
    call encrypt_block(k, k%factor)
  end subroutine start_gcm

  subroutine encrypt(turn, block)      ! 16 bytes
    character(len=1), intent(in) :: turn(:)
    character(len=1), intent(inout) :: block(:)
    integer :: s(16), n(16), i, j, r, all, first
    do i = 1, 16
      s(i) = ieor(ichar(block(i)), ichar(turn(i)))
    end do
    do r = 1, rounds
      do i = 0, 3                      ! column i. Row j comes from j columns further
        do j = 0, 3
          n(4*i + j + 1) = box(s(4*mod(i + j, 4) + j + 1) + 1)
        end do
      end do
      do i = 0, 3
        all = ieor(ieor(n(4*i + 1), n(4*i + 2)), ieor(n(4*i + 3), n(4*i + 4)))
        do j = 0, 3
          s(4*i + j + 1) = n(4*i + j + 1)
          first = doubled(ieor(n(4*i + j + 1), n(4*i + mod(j + 1, 4) + 1)))
          if (r < rounds) s(4*i + j + 1) = ieor(ieor(n(4*i + j + 1), all), first)
          s(4*i + j + 1) = ieor(s(4*i + j + 1), ichar(turn(16*r + 4*i + j + 1)))
        end do
      end do
    end do
    do i = 1, 16
      block(i) = achar(s(i))
    end do
  end subroutine encrypt

  subroutine encrypt_block(k, block)   ! 16 bytes
    type(gcm_key), intent(in) :: k
    character(len=1), intent(inout) :: block(:)
    character(len=1) :: b(16)
    integer :: i
    if (k%is_fast) then                ! the encrypted counter comes out where the bytes are 0
      do i = 1, 16
        b(i) = block(i)
        block(i) = achar(0)
      end do
      call counter_blocks(k%turn, b, block)
    else
      call encrypt(k%turn, block)
    end if
  end subroutine encrypt_block

  ! ------ Counter mode

  subroutine set_counter(counter, nonce, n)
    character(len=1), intent(inout) :: counter(:)
    character(len=1), intent(in) :: nonce(:)
    integer, intent(in) :: n
    integer :: i
    do i = 1, 12
      counter(i) = nonce(i)
    end do
    do i = 0, 3
      counter(16 - i) = achar(iand(ishft(n, -8*i), 255))
    end do
  end subroutine set_counter

  subroutine change(k, nonce, bytes)   ! hides or shows them
    type(gcm_key), intent(in) :: k
    character(len=1), intent(in) :: nonce(:)
    character(len=1), intent(inout) :: bytes(:)
    character(len=1) :: b(16)
    integer :: i, at, done
    done = 0
    if (k%is_fast .and. size(bytes) >= 16) then
      done = size(bytes)/16
      call set_counter(b, nonce, 2)
      call counter_blocks(k%turn, b, bytes(1:16*done))
    end if
    do i = done, (size(bytes) - 1)/16
      call set_counter(b, nonce, i + 2)
      call encrypt_block(k, b)
      do at = 1, min(16, size(bytes) - 16*i)
        bytes(16*i + at) = achar(ieor(ichar(bytes(16*i + at)), ichar(b(at))))
      end do
    end do
  end subroutine change

  ! ------ The sum

  function eight(b, at) result(r)      ! the highest byte first
    character(len=1), intent(in) :: b(:)
    integer, intent(in) :: at
    integer(int64) :: r
    integer :: i
    r = 0
    do i = at, at + 7
      r = ior(ishft(r, 8), int(ichar(b(i)), int64))
    end do
  end function eight

  subroutine put_eight(b, at, n)
    character(len=1), intent(inout) :: b(:)
    integer, intent(in) :: at
    integer(int64), intent(in) :: n
    integer :: i
    do i = 0, 7
      b(at + i) = achar(int(iand(ishft(n, 8*i - 56), 255_int64)))
    end do
  end subroutine put_eight

  subroutine multiply(factor, sum)     ! sum := sum * factor. The first bit of the first byte is the coefficient of x**0
    character(len=1), intent(in) :: factor(:)
    character(len=1), intent(inout) :: sum(:)
    integer(int64), parameter :: feedback = -2233785415175766016_int64                 ! 11100001 in the first byte
    integer(int64) :: x(2), v(2), z(2), last
    integer :: i, j
    v(1) = eight(factor, 1)
    v(2) = eight(factor, 9)
    x(1) = eight(sum, 1)
    x(2) = eight(sum, 9)
    z(1) = 0
    z(2) = 0
    do i = 1, 2
      do j = 1, 64
        if (x(i) < 0) z(1) = ieor(z(1), v(1))
        if (x(i) < 0) z(2) = ieor(z(2), v(2))
        x(i) = ishft(x(i), 1)
        last = iand(v(2), 1_int64)
        v(2) = ior(ishft(v(2), -1), ishft(v(1), 63))
        v(1) = ishft(v(1), -1)
        if (last /= 0) v(1) = ieor(v(1), feedback)
      end do
    end do
    call put_eight(sum, 1, z(1))
    call put_eight(sum, 9, z(2))
  end subroutine multiply

  subroutine add(k, sum, bytes)        ! filled up with 0 to whole blocks
    type(gcm_key), intent(in) :: k
    character(len=1), intent(inout) :: sum(:)
    character(len=1), intent(in) :: bytes(:)
    character(len=1) :: b(16)
    integer :: i, at, done
    if (k%is_fast) then
      done = size(bytes)/16
      if (done > 0) call multiply_blocks(k%factor, sum, bytes(1:16*done))
      if (16*done == size(bytes)) return
      do i = 1, 16
        b(i) = achar(0)
        if (16*done + i <= size(bytes)) b(i) = bytes(min(16*done + i, size(bytes)))
      end do
      call multiply_blocks(k%factor, sum, b)
      return
    end if
    do i = 0, (size(bytes) - 1)/16
      do at = 1, min(16, size(bytes) - 16*i)
        sum(at) = achar(ieor(ichar(sum(at)), ichar(bytes(16*i + at))))
      end do
      call multiply(k%factor, sum)
    end do
  end subroutine add

  subroutine make_tag(k, nonce, header, bytes, tag)
    type(gcm_key), intent(in) :: k
    character(len=1), intent(in) :: nonce(:), header(:), bytes(:)
    character(len=1), intent(inout) :: tag(:)
    character(len=1) :: b(16)
    integer :: i
    do i = 1, 16
      tag(i) = achar(0)
    end do
    call add(k, tag, header)
    if (size(bytes) > 0) call add(k, tag, bytes)
    call put_eight(b, 1, 8_int64*size(header))
    call put_eight(b, 9, 8_int64*size(bytes))
    call add(k, tag, b)
    call set_counter(b, nonce, 1)
    call encrypt_block(k, b)
    do i = 1, 16
      tag(i) = achar(ieor(ichar(tag(i)), ichar(b(i))))
    end do
  end subroutine make_tag

  subroutine seal_bytes(k, nonce, header, bytes, tag)   ! a nonce of 12 bytes is used once with a key
    type(gcm_key), intent(in) :: k
    character(len=1), intent(in) :: nonce(:), header(:)
    character(len=1), intent(inout) :: bytes(:), tag(:)
    if (size(bytes) > 0) call change(k, nonce, bytes)
    call make_tag(k, nonce, header, bytes, tag)
  end subroutine seal_bytes

  subroutine open_bytes(k, nonce, header, bytes, tag, is_valid)  ! if not, bytes stay as they are
    type(gcm_key), intent(in) :: k
    character(len=1), intent(in) :: nonce(:), header(:), tag(:)
    character(len=1), intent(inout) :: bytes(:)
    logical, intent(out) :: is_valid
    character(len=1) :: right(16)
    integer :: i, difference
    call make_tag(k, nonce, header, bytes, right)
    difference = 0
    do i = 1, 16
      difference = ior(difference, ieor(ichar(right(i)), ichar(tag(i))))
    end do
    is_valid = difference == 0
    if (is_valid .and. size(bytes) > 0) call change(k, nonce, bytes)
  end subroutine open_bytes
end module gcm
