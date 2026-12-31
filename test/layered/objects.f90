! Objects in memory for tests. While one is on its way, others go on with the disk: test_hook
module objects
  use, intrinsic :: iso_fortran_env, only: int64
  use local_device, only: random, is_dead
  implicit none
  private
  public :: put_object, get_object, get_whole_object, remove_object, list_objects, object_there, object_missing, object_failed, &
            is_down, object_count, make_objects, hook, puts
  integer, parameter :: object_there = 0, object_missing = 1, object_failed = 2
  type :: thing
    character(len=16) :: name = ''
    character(len=1), allocatable :: b(:)
  end type thing
  type(thing) :: t(20000)
  integer :: count = 0, puts = 0
  logical :: is_down = .false., is_inside = .false.
  abstract interface
    subroutine on_object(is_list, is_stored)
      logical, intent(in) :: is_list, is_stored
    end subroutine on_object
  end interface
  procedure(on_object), pointer :: hook => null()
contains
  subroutine make_objects()
    integer :: i
    do i = 1, count
      if (allocated(t(i)%b)) deallocate (t(i)%b)
    end do
    count = 0
  end subroutine make_objects
  function place(name) result(r)
    character(len=*), intent(in) :: name
    integer :: r
    do r = 1, count
      if (t(r)%name == name) return
    end do
    r = 0
  end function place
  subroutine call_hook(is_list, is_stored)
    logical, intent(in) :: is_list, is_stored
    if (is_inside .or. .not. associated(hook)) return
    is_inside = .true.
    call hook(is_list, is_stored)
    is_inside = .false.
  end subroutine call_hook
  subroutine put_object(name, b, is_done)
    character(len=*), intent(in) :: name
    character(len=1), intent(in) :: b(:)
    logical, intent(out) :: is_done
    integer :: i
    call call_hook(.false., .false.)
    is_done = .not. (is_down .or. is_dead)
    if (.not. is_done) return
    puts = puts + 1
    i = place(name)
    if (i == 0) then
      count = count + 1
      i = count
    end if
    t(i)%name = name
    t(i)%b = b
    if (name /= 'now' .and. random(100) == 0) t(i)%b(size(b)/2) = achar(ieor(ichar(b(size(b)/2)), 4))       ! damaged on its way
    call call_hook(name == 'now', .true.)
    is_done = random(100) > 1          ! the answer may get lost
  end subroutine put_object
  subroutine get_object(name, first, b, answer, is_patient)
    character(len=*), intent(in) :: name
    integer(int64), intent(in) :: first
    character(len=1), intent(inout) :: b(:)
    integer, intent(out) :: answer
    logical, intent(in), optional :: is_patient
    integer :: i
    associate (unused => is_patient); end associate
    answer = object_failed
    if (is_down .or. is_dead) return
    answer = object_missing
    i = place(name)
    if (i == 0) return
    if (first + size(b) > size(t(i)%b)) error stop 'read behind an object'
    b = t(i)%b(first + 1:first + size(b))
    answer = object_there
  end subroutine get_object
  subroutine get_whole_object(name, b, answer)
    character(len=*), intent(in) :: name
    character(len=1), allocatable, intent(out) :: b(:)
    integer, intent(out) :: answer
    integer :: i
    answer = object_failed
    if (is_down .or. is_dead) return
    answer = object_missing
    i = place(name)
    if (i > 0) then
      b = t(i)%b
      answer = object_there
    end if
  end subroutine get_whole_object
  subroutine remove_object(name, is_done)
    character(len=*), intent(in) :: name
    logical, intent(out) :: is_done
    integer :: i
    is_done = .not. (is_down .or. is_dead)
    i = place(name)
    if (.not. is_done .or. i == 0) return
    if (i < count) t(i) = t(count)
    count = count - 1
  end subroutine remove_object
  subroutine list_objects(after, names, is_last, is_done)        ! at most 7 at once
    character(len=*), intent(in) :: after
    character(len=16), allocatable, intent(out) :: names(:)
    logical, intent(out) :: is_last, is_done
    character(len=16) :: least, before
    integer :: i
    allocate (names(0))
    is_last = .true.
    is_done = .not. (is_down .or. is_dead)
    before = after
    do while (is_done .and. size(names) < 7)
      least = '~'
      do i = 1, count
        if (t(i)%name > before .and. t(i)%name < least) least = t(i)%name
      end do
      if (least == '~') return
      names = [names, least]
      before = least
    end do
    is_last = .false.
  end subroutine list_objects
  function object_count() result(r)    ! without the list
    integer :: r
    r = count
    if (place('now') > 0) r = count - 1
  end function object_count
end module objects

module layer_lock                      ! one thread. It only finds locks that are taken twice or given twice
  implicit none
  private
  public :: hold, release, wait_for_upload, tell_change, is_held_now
  logical :: is_held_now = .false.
contains
  subroutine hold()
    if (is_held_now) error stop 'lock taken twice'
    is_held_now = .true.
  end subroutine hold
  subroutine release()
    if (.not. is_held_now) error stop 'lock given twice'
    is_held_now = .false.
  end subroutine release
  subroutine wait_for_upload(is_done)
    logical, intent(out) :: is_done
    is_done = .false.
  end subroutine wait_for_upload
  subroutine tell_change(is_done)
    logical, intent(in) :: is_done
    if (is_held_now .and. is_done) error stop 'told while the lock is taken'
  end subroutine tell_change
end module layer_lock
