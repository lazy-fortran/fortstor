! The list of objects that tells one state of a layered disk, and which objects lists need. The list has its mark, the number of the
! local device that wrote it, the next number of an object, the bytes of its middle part and this part: for each region its number,
! length, number of pieces, and their starts and objects. A SHA-256 of all this follows. And reading what a region has in objects
module object_list
  use, intrinsic :: iso_fortran_env, only: int64
  use byte_numbers, only: number_at, put_number, get_hash
  use layer_table, only: region_state
  use objects, only: get_object, get_whole_object, object_there, object_missing
  implicit none
  private
  public :: list_name, name_of, make_list, read_list, objects_of, is_in, fetch

  character(len=*), parameter :: list_name = 'now', list_mark = 'fslayer1'

contains

  function name_of(object) result(r)
    integer(int64), intent(in) :: object
    character(len=16) :: r
    write (r, '(z16.16)') object
  end function name_of

  subroutine make_list(states, owner, next, b)
    type(region_state), intent(in) :: states(:)
    integer(int64), intent(in) :: owner, next
    character(len=1), allocatable, intent(out) :: b(:)
    integer :: at, i, j, n
    n = 0
    do i = 1, size(states)
      if (states(i)%pieces > 0) n = n + 24 + 16*states(i)%pieces
    end do
    allocate (b(n + 64))
    do i = 1, 8
      b(i) = list_mark(i:i)
    end do
    call put_number(b, 9, owner)
    call put_number(b, 17, next)
    call put_number(b, 25, int(n, int64))
    at = 33
    do i = 1, size(states)
      if (states(i)%pieces == 0) cycle
      call put_number(b, at, int(i - 1, int64))
      call put_number(b, at + 8, states(i)%uploaded)
      call put_number(b, at + 16, int(states(i)%pieces, int64))
      at = at + 24
      do j = 1, states(i)%pieces
        call put_number(b, at, states(i)%start(j))
        call put_number(b, at + 8, states(i)%object(j))
        at = at + 16
      end do
    end do
    call get_hash(b(1:n + 32), b(n + 33:n + 64))
  end subroutine make_list

  subroutine read_list(states, is_there, owner, next, is_done)   ! Not done: no answer, or it is damaged
    type(region_state), intent(inout) :: states(:)
    logical, intent(out) :: is_there, is_done
    integer(int64), intent(out) :: owner, next
    character(len=1), allocatable :: b(:)
    character(len=1) :: hash(32)
    integer :: answer, at, r, j, n
    owner = 0
    next = 1
    call get_whole_object(list_name, b, answer)
    is_there = answer == object_there
    is_done = is_there .or. answer == object_missing
    if (.not. is_there) return
    is_done = size(b) >= 64
    if (is_done) call get_hash(b(1:size(b) - 32), hash)
    if (is_done) is_done = all(hash == b(size(b) - 31:)) .and. b(1) == list_mark(1:1) .and. b(8) == list_mark(8:8)
    if (.not. is_done) return
    owner = number_at(b, 9)
    next = number_at(b, 17)
    n = int(number_at(b, 25))
    at = 33
    do while (at < 33 + n)
      r = int(number_at(b, at))
      is_done = r < size(states)
      if (.not. is_done) return
      associate (s => states(r + 1))
        s%uploaded = number_at(b, at + 8)
        s%written = s%uploaded
        s%bound = s%uploaded
        s%pieces = int(number_at(b, at + 16))
        at = at + 24
        do j = 1, s%pieces
          s%start(j) = number_at(b, at)
          s%object(j) = number_at(b, at + 8)
          at = at + 16
        end do
      end associate
    end do
  end subroutine read_list

  subroutine objects_of(states, list)  ! in order
    type(region_state), intent(in) :: states(:)
    integer(int64), allocatable, intent(out) :: list(:)
    integer :: i, n
    allocate (list(sum(states%pieces)))
    n = 0
    do i = 1, size(states)
      list(n + 1:n + states(i)%pieces) = states(i)%object(1:states(i)%pieces)
      n = n + states(i)%pieces
    end do
    call sort(list)
  end subroutine objects_of

  subroutine sort(a)                   ! J. W. J. Williams, Algorithm 232: Heapsort (1964)
    integer(int64), intent(inout) :: a(:)
    integer :: i, n
    n = size(a)
    do i = n/2, 1, -1
      call sink(a, i, n)
    end do
    do i = n, 2, -1
      a([1, i]) = a([i, 1])
      call sink(a, 1, i - 1)
    end do
  end subroutine sort

  subroutine sink(a, first, n)
    integer(int64), intent(inout) :: a(:)
    integer, intent(in) :: first, n
    integer :: i, child
    i = first
    do while (2*i <= n)
      child = 2*i
      if (child < n) then
        if (a(child + 1) > a(child)) child = child + 1
      end if
      if (a(i) >= a(child)) return
      a([i, child]) = a([child, i])
      i = child
    end do
  end subroutine sink

  function is_in(list, object) result(r)
    integer(int64), intent(in) :: list(:), object
    logical :: r
    integer :: low, high, middle
    low = 1
    high = size(list)
    do while (low < high)
      middle = (low + high)/2
      if (list(middle) < object) low = middle + 1
      if (list(middle) >= object) high = middle
    end do
    r = .false.
    if (size(list) > 0) r = list(low) == object
  end function is_in
  subroutine fetch(s, at, bytes, is_done, is_patient)            ! from the byte at of the region on. What was never uploaded is 0
    type(region_state), intent(in) :: s
    integer(int64), intent(in) :: at
    character(len=1), intent(inout) :: bytes(:)
    logical, intent(out) :: is_done
    logical, intent(in), optional :: is_patient      ! as in objects
    integer(int64) :: first, behind, i
    integer :: j, answer
    is_done = .true.
    do i = max(1_int64, s%uploaded - at + 1), size(bytes)
      bytes(i) = achar(0)
    end do
    do j = 1, s%pieces
      first = max(at, s%start(j))
      behind = s%uploaded
      if (j < s%pieces) behind = s%start(j + 1)
      behind = min(behind, at + size(bytes))
      if (first >= behind) cycle
      call get_object(name_of(s%object(j)), first - s%start(j), bytes(first - at + 1:behind - at), answer, is_patient)
      is_done = is_done .and. answer == object_there
    end do
  end subroutine fetch
end module object_list
