! Names for values and maps, sorted, in memory
module names
  use, intrinsic :: iso_fortran_env, only: int64
  use byte_numbers, only: are_equal, copy_part, clear_part
  use writing, only: trouble, trouble_full
  implicit none
  private
  public :: name_entry, name, name_count, name_limit, name_length, find_name, name_at, enter_name, set_name, remove_name, &
            forget_removed, count_of, names_value, names_map, names_folder, names_layers

  integer, parameter :: names_value = 1, names_map = 2, names_folder = 3, names_layers = 4  ! what a name leads to
  integer, parameter :: name_limit = 1000, name_length = 100
  type :: name_entry
    character(len=1) :: text(name_length)
    integer :: length
    integer :: kind                    ! 0: removed
    character(len=1) :: hash(32)
    integer(int64) :: count, time      ! number of the change
    logical :: is_new                  ! not on the disk yet
  end type name_entry
  type(name_entry) :: name(name_limit) ! sorted
  integer :: name_count = 0

contains

  function is_before(a, text) result(r)              ! name a stands before the text
    integer, intent(in) :: a
    character(len=1), intent(in) :: text(:)
    logical :: r
    integer :: i
    do i = 1, min(name(a)%length, size(text))
      r = ichar(name(a)%text(i)) < ichar(text(i))
      if (name(a)%text(i) /= text(i)) return
    end do
    r = name(a)%length < size(text)
  end function is_before

  function place_for(text) result(n)   ! of the first name that is not before it
    character(len=1), intent(in) :: text(:)
    integer :: n, behind, middle
    n = 1
    behind = name_count + 1
    do while (n < behind)
      middle = (n + behind)/2
      if (is_before(middle, text)) n = middle + 1
      if (n <= middle) behind = middle
    end do
  end function place_for

  function has_text(n, text) result(r)
    integer, intent(in) :: n
    character(len=1), intent(in) :: text(:)
    logical :: r
    r = n <= name_count
    if (r) r = name(n)%length == size(text)
    if (r) r = are_equal(text, name(n)%text(1:size(text)))
  end function has_text

  function find_name(text) result(n)   ! 0 if there is none
    character(len=1), intent(in) :: text(:)
    integer :: n
    n = place_for(text)
    if (.not. has_text(n, text)) n = 0
    if (n == 0) return
    if (name(n)%kind == 0) n = 0
  end function find_name

  function count_of(text) result(r)    ! number of the change that a name has, also a removed one. -1: it was never there
    character(len=1), intent(in) :: text(:)
    integer(int64) :: r
    integer :: n
    r = -1
    n = place_for(text)
    if (has_text(n, text)) r = name(n)%count
  end function count_of

  subroutine name_at(n, text, length, kind, hash, time)
    integer, intent(in) :: n
    character(len=1), intent(inout) :: text(:), hash(:)
    integer, intent(out) :: length, kind
    integer(int64), intent(out) :: time
    length = name(n)%length
    kind = name(n)%kind
    time = name(n)%time
    call copy_part(name(n)%text, 1, text, 1, length)
    call copy_part(name(n)%hash, 1, hash, 1, 32)
  end subroutine name_at

  subroutine enter_name(text, kind, hash, count, time, is_new)
    character(len=1), intent(in) :: text(:), hash(:)
    integer, intent(in) :: kind
    integer(int64), intent(in) :: count, time
    logical, intent(in) :: is_new
    integer :: n, i
    n = place_for(text)
    if (.not. has_text(n, text)) then
      if (name_count == name_limit .or. size(text) > name_length) then
        trouble = trouble_full
        return
      end if
      do i = name_count, n, -1
        name(i + 1) = name(i)
      end do
      name_count = name_count + 1
      name(n)%length = size(text)
      call copy_part(text, 1, name(n)%text, 1, size(text))
    end if
    name(n)%kind = kind
    call copy_part(hash, 1, name(n)%hash, 1, 32)
    name(n)%count = count
    name(n)%time = time
    name(n)%is_new = is_new
  end subroutine enter_name

  subroutine set_name(text, kind, hash)              ! it takes effect with commit
    character(len=1), intent(in) :: text(:), hash(:)
    integer, intent(in) :: kind
    call enter_name(text, kind, hash, 0_int64, 0_int64, .true.)
  end subroutine set_name

  subroutine remove_name(text)
    character(len=1), intent(in) :: text(:)
    character(len=1) :: hash(32)
    call clear_part(hash, 1, 32)
    if (find_name(text) > 0) call enter_name(text, 0, hash, 0_int64, 0_int64, .true.)
  end subroutine remove_name

  subroutine forget_removed()          ! a store of one place needs no traces of them behind a start record
    integer :: i, n
    n = 0
    do i = 1, name_count
      if (name(i)%kind == 0) cycle
      n = n + 1
      if (n < i) name(n) = name(i)
    end do
    name_count = n
  end subroutine forget_removed
end module names
