! Zstandard by fortzip. The level can be changed at any time, since every level is read in the same way
module compression
  use, intrinsic :: iso_fortran_env, only: int8, int64
  use, intrinsic :: iso_c_binding, only: c_loc, c_f_pointer
  use fortzip, only: zstd_compress_into, zstd_decompress_into, zstd_write_work_t, zstd_read_work_t, ZIP_OK
  implicit none
  private
  public :: compress, expand, expand_with, expanding, compression_level

  integer :: compression_level = 3     ! 0: as it is, otherwise 1 to 9
  type :: expanding                    ! memory for one thread
    private
    type(zstd_read_work_t) :: work
  end type expanding
  type(zstd_write_work_t) :: write_work
  type(expanding) :: read_work

contains

  subroutine compress(bytes, goal, length)           ! length 0: they would shrink by less than an eighth and stay as they are
    character(len=1), intent(in), target, contiguous :: bytes(:)
    character(len=1), intent(inout), target, contiguous :: goal(:)
    integer, intent(out) :: length
    integer(int8), pointer, contiguous :: from(:), to(:)
    integer(int64) :: n
    integer :: status, most
    length = 0
    most = min(size(goal), size(bytes) - size(bytes)/8)
    if (compression_level == 0 .or. most < 16) return
    call c_f_pointer(c_loc(bytes), from, [size(bytes)])
    call c_f_pointer(c_loc(goal), to, [most])
    call zstd_compress_into(from, to, n, status, write_work, compression_level, .false.)
    if (status == ZIP_OK) length = int(n)            ! without its own check, since the envelope has one
  end subroutine compress

  subroutine expand(bytes, goal, is_done)
    character(len=1), intent(in), contiguous :: bytes(:)
    character(len=1), intent(inout), contiguous :: goal(:)
    logical, intent(out) :: is_done
    call expand_with(read_work, bytes, goal, is_done)
  end subroutine expand

  ! May run in several threads, each with its own memory. With least it ends when goal has so many bytes, which nobody has checked
  subroutine expand_with(x, bytes, goal, is_done, least)
    type(expanding), intent(inout) :: x
    character(len=1), intent(in), target, contiguous :: bytes(:)
    character(len=1), intent(inout), target, contiguous :: goal(:)
    logical, intent(out) :: is_done
    integer(int64), intent(in), optional :: least
    integer(int8), pointer, contiguous :: from(:), to(:)
    integer(int64) :: n
    integer :: status
    is_done = size(bytes) > 0
    if (.not. is_done) return
    call c_f_pointer(c_loc(bytes), from, [size(bytes)])
    call c_f_pointer(c_loc(goal), to, [size(goal)])
    call zstd_decompress_into(from, to, n, status, x%work, least)
    is_done = status == ZIP_OK .and. n == size(goal)
    if (present(least)) is_done = status == ZIP_OK .and. n >= least
  end subroutine expand_with
end module compression
