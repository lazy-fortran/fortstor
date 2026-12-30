! Reads of what is in the local file, by many threads at a time and beside changes
module present_reads
  use, intrinsic :: iso_fortran_env, only: int64
  use kept_blocks, only: use_block
  use layer_lock, only: hold, release
  use layer_table, only: block_bytes, is_remote
  use local_device, only: device_read
  implicit none
  private
  public :: read_present

contains

  ! Not done: a part is in the bucket. The block may go before it is read, so the reader has to check
  subroutine read_present(at, bytes, is_done)
    integer(int64), intent(in) :: at
    character(len=1), intent(inout), contiguous :: bytes(:)
    logical, intent(out) :: is_done
    integer(int64) :: b, first, last
    first = at/block_bytes
    last = (at + size(bytes) - 1)/block_bytes
    call hold()
    is_done = .not. any(is_remote(first + 1:last + 1))
    do b = first, last
      if (is_done) call use_block(b)
    end do
    call release()
    if (is_done) call device_read(at, bytes, is_done)
  end subroutine read_present
end module present_reads
