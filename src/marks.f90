! What something leads to, for cleaning.f90: a second index, which needs no more memory for many values than for few. Its files lie
! in free regions and nothing names them, so after a power cut they are gone.
module marks
  use, intrinsic :: iso_fortran_env, only: int64
  use byte_numbers, only: number_at
  use packs, only: p, pack_count
  use writing, only: trouble, trouble_damage
  use sorted_runs, only: index_table, make_index_table, change_memory, clear_index_table, add_entry, find_entry, &
                         is_index_full
  use merges, only: flush_entries
  use values, only: value_place, find_value, values_index
  implicit none
  private
  public :: start_marks, end_marks, mark, mark_of, mark_node, mark_rounds, is_marking, marks_index, is_alive, is_read

  integer, parameter :: is_alive = 1, is_read = 2    ! is_read: a folder or a list of pieces, and what it leads to is known
  type(index_table) :: marks_index
  logical :: is_marking = .false.
  integer :: mark_rounds = 0           ! changes when values may go

contains

  subroutine start_marks()
    integer :: i
    if (.not. allocated(marks_index%f)) then
      call make_index_table(marks_index, values_index%memory_limit, values_index%blocks_in_file, values_index%file_limit, &
                            values_index%filter_slots)
    end if
    if (marks_index%memory_limit < values_index%memory_limit) call change_memory(marks_index, values_index%memory_limit)
    call clear_index_table(marks_index)
    do i = 1, pack_count
      p(i)%alive = 0
    end do
    is_marking = .true.
    mark_rounds = mark_rounds + 1
  end subroutine start_marks

  subroutine end_marks()
    if (is_marking) call clear_index_table(marks_index)
    is_marking = .false.
  end subroutine end_marks

  function mark_of(hash) result(r)     ! 0: none
    character(len=1), intent(in) :: hash(:)
    integer :: r
    integer(int64) :: a, b
    logical :: is_done
    call find_entry(marks_index, number_at(hash, 1), number_at(hash, 9), number_at(hash, 17), a, b, is_done)
    if (.not. is_done .and. trouble == 0) trouble = trouble_damage
    r = int(a)
  end function mark_of

  subroutine mark(hash, new, is_done)  ! is_done is false if there is no such value
    character(len=1), intent(in) :: hash(:)
    integer, intent(in) :: new
    logical, intent(out) :: is_done
    type(value_place) :: place
    integer :: old
    old = mark_of(hash)
    is_done = trouble == 0
    if (.not. is_done .or. old >= new) return
    if (old == 0) then
      call find_value(hash, place, is_done)
      is_done = is_done .and. place%kind /= 0
      if (.not. is_done) return
      if (place%pack > 0) p(place%pack)%alive = p(place%pack)%alive + max(1, place%size)
    end if
    if (is_index_full(marks_index)) call flush_entries(marks_index, is_done)
    if (.not. is_done .and. trouble == 0) trouble = trouble_damage
    if (is_done) call add_entry(marks_index, number_at(hash, 1), number_at(hash, 9), number_at(hash, 17), int(new, int64), 0_int64)
  end subroutine mark

  subroutine mark_node(hash)           ! of a map that is being read. If it is not there, reading notices
    character(len=1), intent(in) :: hash(:)
    logical :: is_there
    if (is_marking) call mark(hash, is_alive, is_there)
  end subroutine mark_node
end module marks
