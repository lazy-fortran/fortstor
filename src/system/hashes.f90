! SHA-256 for programs that fpm builds, by the library of the system if there is one. FortOS has its own module with this name
module hashes
  use, intrinsic :: iso_fortran_env, only: int64
  use fortstd_hash, only: sha256_stream_t, sha256_stream_init, sha256_stream_update, sha256_stream_final
  implicit none
  private
  public :: hash_state, start_hash, add_to_hash, end_hash

  type :: hash_state
    type(sha256_stream_t) :: stream
    integer(int64) :: h(8)             ! the result as numbers of 32 bits
  end type hash_state

contains

  subroutine start_hash(x)
    type(hash_state), intent(inout) :: x
    call sha256_stream_init(x%stream)
  end subroutine start_hash

  subroutine add_to_hash(x, bytes)
    type(hash_state), intent(inout) :: x
    character(len=1), intent(in), contiguous :: bytes(:)
    call sha256_stream_update(x%stream, bytes, size(bytes))
  end subroutine add_to_hash

  subroutine end_hash(x, text)         ! 64 hexadecimal digits
    type(hash_state), intent(inout) :: x
    character(len=64), intent(out) :: text
    character(len=16), parameter :: digits = '0123456789abcdef'
    integer :: i
    text = sha256_stream_final(x%stream)
    if (text == '') error stop 'the library of the system for SHA-256 fails'
    x%h = 0
    do i = 1, 64
      x%h((i + 7)/8) = 16*x%h((i + 7)/8) + index(digits, text(i:i)) - 1
    end do
  end subroutine end_hash
end module hashes
