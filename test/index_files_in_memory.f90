! Index files for tests. A place is free again when the saved list of runs does not name it. A damaged block cannot be read.
module index_files
  use, intrinsic :: iso_fortran_env, only: int64
  use byte_numbers, only: copy_part
  implicit none
  private
  public :: index_block, index_first, write_index_file, read_index_block, open_places, keep_place, free_others, damage_place, &
            repair_places, writes_left, files_written
  integer, parameter :: index_block = 8176, index_first = 8048
  character(len=1), allocatable :: bytes(:)
  integer, allocatable :: state(:)     ! 0 free, 1 written, 2 to be kept
  integer, allocatable :: damaged(:)   ! block, -1: none
  integer :: place_size = 0
  integer :: writes_left = -1, files_written = 0     ! -1: any number

contains

  subroutine open_places(count, size_of_file)
    integer, intent(in) :: count, size_of_file
    integer :: i
    place_size = size_of_file
    allocate (bytes(count*size_of_file), state(count), damaged(count))
    do i = 1, count
      state(i) = 0
      damaged(i) = -1
    end do
  end subroutine open_places

  subroutine write_index_file(content, address, hash, is_done)
    character(len=1), intent(in) :: content(:)
    integer(int64), intent(out) :: address
    character(len=1), intent(inout) :: hash(:)
    logical, intent(out) :: is_done
    integer :: i
    address = 0
    is_done = writes_left /= 0
    if (.not. is_done) return
    if (writes_left > 0) writes_left = writes_left - 1
    is_done = .false.
    do i = 1, size(state)
      if (state(i) /= 0) cycle
      state(i) = 1
      damaged(i) = -1
      address = i
      call copy_part(content, 1, bytes, (i - 1)*place_size + 1, size(content))
      files_written = files_written + 1
      is_done = .true.
      exit
    end do
    do i = 1, size(hash)
      hash(i) = achar(mod(int(address) + i, 256))
    end do
  end subroutine write_index_file

  subroutine read_index_block(address, length, b, behind, content, is_done)
    integer(int64), intent(in) :: address
    integer, intent(in) :: length, b, behind
    character(len=1), intent(inout) :: content(:)
    logical, intent(out) :: is_done
    integer :: at
    at = 0
    if (b > 0) at = index_first + (b - 1)*index_block
    is_done = state(int(address)) /= 0 .and. damaged(int(address)) /= b .and. behind <= length .and. at + size(content) <= length
    if (is_done) call copy_part(bytes, (int(address) - 1)*place_size + at + 1, content, 1, size(content))
  end subroutine read_index_block

  subroutine keep_place(address)
    integer(int64), intent(in) :: address
    state(int(address)) = 2
  end subroutine keep_place

  subroutine free_others()
    integer :: i
    do i = 1, size(state)
      state(i) = max(0, state(i) - 1)
    end do
  end subroutine free_others

  subroutine damage_place(place, b)
    integer, intent(in) :: place, b
    damaged(place) = b
  end subroutine damage_place

  subroutine repair_places()
    integer :: i
    do i = 1, size(damaged)
      damaged(i) = -1
    end do
  end subroutine repair_places
end module index_files
