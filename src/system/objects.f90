! The slow part of a layered disk: objects in a bucket whose names begin with a prefix. Several threads may ask at the same time
module objects
  use, intrinsic :: iso_fortran_env, only: int64
  use, intrinsic :: iso_c_binding, only: c_loc, c_f_pointer
  use fortstd_parallel, only: lock_t, bell_t, lock_take, lock_give, bell_wait, bell_ring
  use fortstd_status, only: status_t, STD_ERR_NOT_FOUND
  use fortstd_string, only: string_list_t
  use fortstd_system, only: time_steady
  use request_pace, only: pace, learn
  use s3, only: s3_bucket, s3_open, s3_end_with, s3_get, s3_put, s3_remove, s3_list
  implicit none
  private
  public :: open_objects, put_object, get_object, get_whole_object, remove_object, list_objects, is_answering, &
            object_there, object_missing, object_failed, patient_limit, end_puts

  integer, parameter :: object_there = 0, object_missing = 1, object_failed = 2, connections = 64
  type(s3_bucket), target :: bucket(connections)
  logical :: is_taken(connections) = .false.
  integer :: patient = 0               ! connections that patient requests have
  type(pace) :: allowed                ! for them, never all, so that others do not wait behind them
  logical, protected :: is_answering = .true.        ! the bucket did what a request asked, and none that began later has failed
  integer(int64) :: begun(connections) = 0, last_answer = 0
  logical, target :: is_ending = .false.             ! objects on their way to the bucket are given up
  type(lock_t) :: lock
  type(bell_t) :: bell
  character(len=:), allocatable :: prefix

contains

  subroutine open_objects(url, name, region, key, secret, before, is_done)       ! before: the prefix, with its / at the end
    character(len=*), intent(in) :: url, name, region, key, secret, before
    logical, intent(out) :: is_done
    type(status_t) :: status
    integer :: i
    prefix = before
    is_done = .true.
    do i = 1, connections              ! each connects when it is first needed
      call s3_open(bucket(i), url, name, region, key, secret, status)
      is_done = is_done .and. status%ok()
      call s3_end_with(bucket(i), is_ending)
    end do
  end subroutine open_objects

  subroutine end_puts(is_end)          ! an object is there as a whole or not at all, so nothing is lost but the time
    logical, intent(in) :: is_end
    is_ending = is_end
  end subroutine end_puts

  subroutine take(i, is_patient)
    integer, intent(out) :: i
    logical, intent(in), optional :: is_patient      ! nobody waits for the answer
    logical :: has_limit
    has_limit = .false.
    if (present(is_patient)) has_limit = is_patient
    call lock_take(lock)
    do while (has_limit .and. patient >= allowed%limit)
      call bell_wait(bell, lock)
    end do
    if (has_limit) patient = patient + 1
    do
      do i = 1, connections
        if (.not. is_taken(i)) exit
      end do
      if (i <= connections) exit
      call bell_wait(bell, lock)
    end do
    is_taken(i) = .true.
    begun(i) = time_steady()
    call lock_give(lock)
  end subroutine take

  subroutine give(i, status, is_patient, bytes)
    integer, intent(in) :: i
    type(status_t), intent(in) :: status
    logical, intent(in), optional :: is_patient
    integer, intent(in), optional :: bytes           ! of the answer
    integer(int64) :: now
    logical :: is_right
    is_right = status%ok() .or. status%code == STD_ERR_NOT_FOUND
    call lock_take(lock)
    now = time_steady()
    if (present(bytes)) call learn(allowed, int(bytes, int64), begun(i), now, is_right)
    if (is_right) then
      is_answering = .true.
      last_answer = now
    else if (begun(i) > last_answer) then            ! else it tells about a time before that answer
      is_answering = .false.
    end if
    is_taken(i) = .false.
    if (present(is_patient)) patient = patient - merge(1, 0, is_patient)
    call bell_ring(bell, for_all=.true.)             ! the first in the line may not be allowed yet
    call lock_give(lock)
  end subroutine give

  integer function patient_limit()     ! requests at the same time of which nobody waits for the answer
    call lock_take(lock)
    patient_limit = allowed%limit
    call lock_give(lock)
  end function patient_limit

  subroutine put_object(name, b, is_done)
    character(len=*), intent(in) :: name
    character(len=1), intent(in), target, contiguous :: b(:)
    logical, intent(out) :: is_done
    type(status_t) :: status
    character(len=size(b)), pointer :: text
    integer :: i
    call c_f_pointer(c_loc(b), text)
    call take(i)
    call s3_put(bucket(i), prefix//name, text, status)
    call give(i, status)
    is_done = status%ok()
  end subroutine put_object

  subroutine get_object(name, first, b, answer, is_patient)      ! the bytes of b, from the byte first on, counted from 0
    character(len=*), intent(in) :: name
    integer(int64), intent(in) :: first
    character(len=1), intent(inout) :: b(:)
    integer, intent(out) :: answer
    logical, intent(in), optional :: is_patient
    character(len=:), allocatable :: text
    type(status_t) :: status
    integer :: i, n
    n = size(b)
    call take(i, is_patient)
    call s3_get(bucket(i), prefix//name, text, status, first, first + n - 1)
    call give(i, status, is_patient, n)
    answer = answer_of(status)
    if (answer == object_there) then
      if (len(text) /= n) answer = object_failed
    end if
    if (answer /= object_there) return
    do i = 1, n
      b(i) = text(i:i)
    end do
  end subroutine get_object

  subroutine get_whole_object(name, b, answer)
    character(len=*), intent(in) :: name
    character(len=1), allocatable, intent(out) :: b(:)
    integer, intent(out) :: answer
    character(len=:), allocatable :: text
    type(status_t) :: status
    integer :: i
    call take(i)
    call s3_get(bucket(i), prefix//name, text, status)
    call give(i, status)
    answer = answer_of(status)
    if (answer /= object_there) return
    allocate (b(len(text)))
    do i = 1, len(text)
      b(i) = text(i:i)
    end do
  end subroutine get_whole_object

  function answer_of(status) result(r)
    type(status_t), intent(in) :: status
    integer :: r
    r = object_failed
    if (status%ok()) r = object_there
    if (status%code == STD_ERR_NOT_FOUND) r = object_missing
  end function answer_of

  subroutine remove_object(name, is_done)
    character(len=*), intent(in) :: name
    logical, intent(out) :: is_done
    type(status_t) :: status
    integer :: i
    call take(i)
    call s3_remove(bucket(i), prefix//name, status)
    call give(i, status)
    is_done = status%ok()
  end subroutine remove_object

  subroutine list_objects(after, names, is_last, is_done)        ! names of another length are not ours and come out cut
    character(len=*), intent(in) :: after
    character(len=16), allocatable, intent(out) :: names(:)
    logical, intent(out) :: is_last, is_done
    type(string_list_t) :: found
    type(status_t) :: status
    integer(int64), allocatable :: sizes(:)
    character(len=:), allocatable :: behind
    integer :: i
    behind = ''
    if (after /= '') behind = prefix//trim(after)
    call take(i)
    call s3_list(bucket(i), prefix, behind, found, sizes, is_last, status)
    call give(i, status)
    is_done = status%ok()
    allocate (names(found%n))
    do i = 1, found%n
      names(i) = found%items(i)%s(len(prefix) + 1:)
    end do
    is_last = is_last .or. found%n == 0
  end subroutine list_objects
end module objects
