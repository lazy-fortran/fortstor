! Index files are envelopes
module index_files
  use, intrinsic :: iso_fortran_env, only: int64
  use envelopes, only: kind_index, first_of_block, in_first, in_others
  use regions, only: for_index
  use blocks, only: read_part
  use writing, only: write_envelope, trouble
  implicit none
  private
  public :: index_block, index_first, write_index_file, read_index_block

  integer, parameter :: index_block = in_others, index_first = in_first ! content of a block, of the first one

contains

  subroutine write_index_file(content, address, hash, is_done)
    character(len=1), intent(in) :: content(:)
    integer(int64), intent(out) :: address
    character(len=1), intent(inout) :: hash(:)
    logical, intent(out) :: is_done
    character(len=1) :: check(32)
    address = -1
    call write_envelope(for_index, kind_index, content, address, hash, check)
    is_done = trouble == 0
  end subroutine write_index_file

  subroutine read_index_block(address, length, b, behind, content, is_done)         ! block b, from 0, as read_part
    integer(int64), intent(in) :: address
    integer, intent(in) :: length, b, behind         ! length: bytes of content that the file has
    character(len=1), intent(inout) :: content(:)
    logical, intent(out) :: is_done
    call read_part(address, length, kind_index, first_of_block(b), max(behind, first_of_block(b) + size(content)), content, is_done)
  end subroutine read_index_block
end module index_files
