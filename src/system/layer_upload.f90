! Saves the state of a layered disk as objects while others go on reading and writing
module layer_upload
  use, intrinsic :: iso_fortran_env, only: int64
  use byte_numbers, only: number_at
  use layer_table, only: region_state, part_bytes, block_bytes, piece_limit, region, writer, next_object, seen_writer, note, &
                         sync_notes, add_piece, note_piece, note_upload
  use local_device, only: device_read
  use object_list, only: list_name, name_of, make_list, read_list, objects_of, is_in
  use objects, only: put_object, get_object, get_whole_object, remove_object, list_objects, object_there, object_missing
  use layer_lock, only: hold, release, tell_change
  use layered_disk, only: sent, dropped, is_sending, is_waiting, is_swept, place_of, read_bytes, sync_all, enter_if_clean, &
                          empty_region, bytes_to_upload
  implicit none
  private
  public :: upload_all

  integer(int64), parameter :: whole_piece = 16777216_int64
  character(len=1) :: first_pages(2*block_bytes)     ! of regions 0 and 1 in the state that is being saved
  integer :: next_region = 0           ! that no thread has taken yet
  logical :: is_right = .true.         ! all regions so far are saved

contains

  ! The state of this moment, while others go on reading and writing. One call at a time. crew calls send_some, and several threads
  ! of it may do that at the same time
  subroutine upload_all(is_done, crew)
    logical, intent(out) :: is_done
    interface
      subroutine crew(send, regions)
        interface
          recursive subroutine send()
          end subroutine send
        end interface
        integer, intent(in) :: regions           ! with something to save
      end subroutine crew
    end interface
    if (.not. is_swept) call sweep(is_swept)
    is_done = bytes_to_upload() == 0 .and. size(dropped) == 0 .and. seen_writer == writer
    if (is_done) return
    call begin_upload(is_done)
    if (.not. is_done) return
    next_region = 0
    is_right = .true.
    call crew(send_some, count(sent%uploaded < sent%written))
    is_done = is_right
    if (is_done) call write_list(is_done)
    call end_upload(is_done)
    if (is_done) call remove_dropped()
  end subroutine upload_all

  subroutine begin_upload(is_done)
    logical, intent(out) :: is_done
    integer :: r
    call hold()
    call sync_all(is_done)
    sent = region
    do r = 0, 1
      if (is_done .and. region(r + 1)%uploaded < region(r + 1)%written) &
        call device_read(r*part_bytes, first_pages(r*block_bytes + 1:(r + 1)*block_bytes), is_done)
    end do
    is_sending = is_done
    call release()
  end subroutine begin_upload

  recursive subroutine send_some()     ! region by region, until all are taken or one fails
    integer :: r
    logical :: is_done
    do
      call hold()
      do while (next_region < size(sent))
        if (sent(next_region + 1)%uploaded < sent(next_region + 1)%written) exit
        next_region = next_region + 1
      end do
      r = next_region
      next_region = next_region + 1
      is_done = is_right .and. r < size(sent)
      call release()
      if (.not. is_done) return
      call send_region(r, is_done)
      if (is_done) cycle
      call hold()
      is_right = .false.
      call release()
    end do
  end subroutine send_some

  recursive subroutine send_region(r, is_done)
    integer, intent(in) :: r
    logical, intent(out) :: is_done
    character(len=1), allocatable :: b(:), copy(:)
    integer(int64) :: start, behind, object
    integer :: answer, i
    is_done = .true.
    associate (s => sent(r + 1))
      do while (is_done .and. s%uploaded < s%written)
        call choose_part(s, start, behind)
        allocate (b(behind - start), copy(behind - start))
        if (r <= 1) then
          do i = 1, size(b)
            b(i) = first_pages(r*block_bytes + start + i)
          end do
        else
          call read_bytes(r*part_bytes + start, b, .false., is_done)
        end if
        call hold()
        object = ior(ishft(iand(writer, 4194303_int64), 40), next_object)
        next_object = next_object + 1
        call release()
        if (is_done) call put_object(name_of(object), b, is_done)
        if (is_done) call get_object(name_of(object), 0_int64, copy, answer)
        if (is_done) is_done = answer == object_there
        do i = 1, size(b)
          is_done = is_done .and. b(i) == copy(i)
        end do
        call note_sent(r, start, behind, object, is_done)
        deallocate (b, copy)
      end do
    end associate
  end subroutine send_region

  subroutine choose_part(s, start, behind)           ! small pieces before it are joined with it, so that there are never many
    type(region_state), intent(in) :: s
    integer(int64), intent(out) :: start, behind
    integer :: j
    start = s%uploaded
    do j = s%pieces, 1, -1
      if (j < piece_limit .and. start - s%start(j) >= min(whole_piece, 2*(s%written - start))) exit
      start = s%start(j)
    end do
    behind = min(s%written, start + whole_piece)
    if (s%written - behind < whole_piece/2) behind = s%written
    behind = max(behind, s%uploaded)   ! what is there already may have left the local device
  end subroutine choose_part

  subroutine note_sent(r, start, behind, object, is_done)
    integer, intent(in) :: r
    integer(int64), intent(in) :: start, behind, object
    logical, intent(inout) :: is_done
    integer(int64) :: b
    integer :: j
    logical :: is_same
    call hold()
    is_same = region(r + 1)%version == sent(r + 1)%version
    if (r > 1 .and. .not. is_same) is_done = .false. ! what was read is a mixture
    if (.not. is_done .or. .not. is_same) dropped = [dropped, object]
    if (is_done) then
      do j = 1, sent(r + 1)%pieces
        if (sent(r + 1)%start(j) >= start) dropped = [dropped, sent(r + 1)%object(j)]
      end do
      call add_piece(sent(r + 1), start, object, behind)
    end if
    if (is_done .and. is_same) call note(note_piece, r, start, object, behind, is_done)
    if (is_done .and. is_same) then
      call add_piece(region(r + 1), start, object, behind)
      do b = start/block_bytes, behind/block_bytes - 1
        call enter_if_clean(place_of(r, b) - 1)
      end do
    end if
    call release()
    if (is_done) call tell_change(.true.)
  end subroutine note_sent

  subroutine end_upload(is_done)
    logical, intent(inout) :: is_done
    integer :: r
    logical :: is_noted
    call hold()
    if (is_done) seen_writer = writer
    is_noted = .true.
    call note(note_upload, 0, next_object, seen_writer, 0_int64, is_noted)
    call sync_notes(is_noted)
    is_sending = .false.
    do r = 2, size(region) - 1
      if (.not. is_waiting(r + 1)) cycle
      is_waiting(r + 1) = .false.
      call empty_region(r, is_noted)
    end do
    is_done = is_done .and. is_noted
    call release()
  end subroutine end_upload

  subroutine write_list(is_done)
    logical, intent(out) :: is_done
    character(len=1), allocatable :: b(:), there(:)
    integer :: answer
    is_done = .true.
    call hold()                        ! no object of the list may get its number again
    call note(note_upload, 0, next_object, seen_writer, 0_int64, is_done)
    call sync_notes(is_done)
    call release()
    call get_whole_object(list_name, there, answer)
    if (answer == object_there) then   ! somebody else may have gone on with these objects
      is_done = is_done .and. size(there) >= 32
      if (is_done) is_done = number_at(there, 9) == writer .or. number_at(there, 9) == seen_writer
    else
      is_done = is_done .and. answer == object_missing .and. seen_writer == 0
    end if
    if (.not. is_done) return
    call make_list(sent, writer, next_object, b)
    call put_object(list_name, b, is_done)
  end subroutine write_list

  ! ------ Objects that nothing needs

  subroutine remove_dropped()          ! after a new list
    integer(int64), allocatable :: listed(:), needed(:), old(:)
    logical, allocatable :: is_left(:)
    integer :: i
    logical :: is_done
    call hold()
    call objects_of(sent, listed)
    call objects_of(region, needed)
    call move_alloc(dropped, old)
    allocate (dropped(0))
    call release()
    allocate (is_left(size(old)))
    do i = 1, size(old)
      is_left(i) = is_in(listed, old(i)) .or. is_in(needed, old(i))
      if (is_left(i)) cycle
      call remove_object(name_of(old(i)), is_done)
      is_left(i) = .not. is_done
    end do
    call hold()
    dropped = [dropped, pack(old, is_left)]
    call release()
  end subroutine remove_dropped

  subroutine sweep(is_done)            ! once after the start: objects of an upload that was cut off
    logical, intent(out) :: is_done
    integer(int64), allocatable :: listed(:), needed(:)
    character(len=16), allocatable :: names(:)
    character(len=16) :: after
    integer(int64) :: object, owner, next
    integer :: i, status
    logical :: is_there, is_last
    call read_list(sent, is_there, owner, next, is_done)
    is_done = is_done .and. owner == writer          ! only the owner may remove, so after its first list
    if (.not. is_done) return
    call hold()
    call objects_of(sent, listed)
    call objects_of(region, needed)
    do i = 1, size(listed)             ! the next list will not name them any more
      if (.not. is_in(needed, listed(i))) dropped = [dropped, listed(i)]
    end do
    call release()
    after = ''
    do
      call list_objects(after, names, is_last, is_done)
      if (.not. is_done) return
      do i = 1, size(names)
        read (names(i), '(z16)', iostat=status) object
        if (names(i) == list_name .or. status /= 0) cycle
        if (.not. (is_in(listed, object) .or. is_in(needed, object))) call remove_object(names(i), is_done)
      end do
      if (is_last) return
      after = names(size(names))
    end do
  end subroutine sweep
end module layer_upload
