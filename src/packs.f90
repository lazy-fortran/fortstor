! The table of all packs. A pack keeps its number as long as it exists. The table is written in pages, and only those that changed.
module packs
  use, intrinsic :: iso_fortran_env, only: int64
  use byte_numbers, only: number_at, put_number, copy_part, clear_part
  use envelopes, only: envelope, stored_size, kind_pack, kind_packs, largest_content
  use regions, only: for_index, for_packs, for_nodes
  use blocks, only: read_part, read_envelope
  use writing, only: write_envelope, trouble
  implicit none
  private
  public :: pack, p, pack_count, open_packs, forget_packs, add_pack, drop_pack, pack_sizes, records_number, set_records, goal_of, &
            read_pack, page_count, page_limit, page_address, page_bytes, largest_page, write_pages, read_page, put_pages, page_entry

  type :: pack
    integer(int64) :: address          ! 0: there is no pack with this number
    integer :: size                    ! of the content
    integer :: records                 ! bytes of them before they were compressed
    logical :: holds_nodes             ! of maps, which die much sooner than values
    integer :: next                    ! free number
    integer(int64) :: alive            ! bytes that something leads to, see cleaning.f90
    character(len=1) :: hash(32)       ! of the whole envelope
  end type pack
  type(pack), allocatable :: p(:)
  integer :: pack_count = 0            ! largest number in use
  integer :: free_number = 0

  integer, parameter :: in_page = 1024, entry_size = 48, page_entry = 40
  integer, parameter :: largest_page = 53248         ! bytes on the disk
  integer :: page_limit = 0
  integer(int64), allocatable :: page_address(:)     ! 0: it was never written
  character(len=1), allocatable :: page_hash(:)
  logical, allocatable :: is_changed(:)
  character(len=1), allocatable :: page(:)

contains

  subroutine open_packs(limit)
    integer, intent(in) :: limit
    if (.not. allocated(p)) then
      page_limit = (limit + in_page - 1)/in_page
      allocate (p(page_limit*in_page), page_address(page_limit), page_hash(32*page_limit), is_changed(page_limit))
      allocate (page(in_page*entry_size))
    end if
    call forget_packs()
  end subroutine open_packs

  subroutine forget_packs()
    integer :: i
    pack_count = 0
    free_number = 0
    do i = 1, page_limit
      page_address(i) = 0
      is_changed(i) = .false.
    end do
  end subroutine forget_packs

  function page_count() result(r)
    integer :: r
    r = (pack_count + in_page - 1)/in_page
  end function page_count

  function page_bytes(i) result(r)     ! on the disk
    integer, intent(in) :: i
    integer :: r
    r = stored_size(min(in_page, pack_count - (i - 1)*in_page)*entry_size)
  end function page_bytes

  subroutine add_pack(address, length, records, hash, n)      ! n is 0 if there are too many
    integer(int64), intent(in) :: address, records             ! records: as set_records
    integer, intent(in) :: length
    character(len=1), intent(in) :: hash(:)
    integer, intent(out) :: n
    n = free_number
    if (n > 0) then
      free_number = p(n)%next
    else
      if (pack_count == size(p)) return
      pack_count = pack_count + 1
      n = pack_count
    end if
    p(n)%address = address
    p(n)%size = length
    call set_records(n, records)
    p(n)%alive = 0
    call copy_part(hash, 1, p(n)%hash, 1, 32)
    is_changed((n - 1)/in_page + 1) = .true.
  end subroutine add_pack

  ! Their bytes before they were compressed, and 2^30 more if they are nodes. So it stands in the pack, in pages and in changes
  function records_number(records, holds_nodes) result(r)
    integer, intent(in) :: records
    logical, intent(in) :: holds_nodes
    integer(int64) :: r
    r = records
    if (holds_nodes) r = r + 1073741824_int64
  end function records_number

  subroutine set_records(n, number)
    integer, intent(in) :: n
    integer(int64), intent(in) :: number
    p(n)%records = int(iand(number, 1073741823_int64))
    p(n)%holds_nodes = iand(number, 1073741824_int64) /= 0
  end subroutine set_records

  function goal_of(holds_nodes) result(r)            ! for its region
    logical, intent(in) :: holds_nodes
    integer :: r
    r = for_packs
    if (holds_nodes) r = for_nodes
  end function goal_of

  function pack_sizes(n) result(r)     ! as pages and changes tell them
    integer, intent(in) :: n
    integer(int64) :: r
    r = ior(int(p(n)%size, int64), ishft(records_number(p(n)%records, p(n)%holds_nodes), 32))
  end function pack_sizes

  subroutine drop_pack(n)              ! no value has its number any more
    integer, intent(in) :: n
    p(n)%address = 0
    p(n)%next = free_number
    free_number = n
    is_changed((n - 1)/in_page + 1) = .true.
  end subroutine drop_pack

  subroutine read_pack(n, position, behind, bytes, is_done)      ! see read_part
    integer, intent(in) :: n, position, behind
    character(len=1), intent(inout) :: bytes(:)
    logical, intent(out) :: is_done
    is_done = n >= 1 .and. n <= pack_count
    if (is_done) is_done = p(n)%address > 0
    if (is_done) call read_part(p(n)%address, p(n)%size, kind_pack, position, behind, bytes, is_done)
  end subroutine read_pack

  ! ------ Pages

  subroutine write_pages()
    integer :: i, k, n, at
    character(len=1) :: hash(32), check(32)
    integer(int64) :: address
    do i = 1, page_count()
      if (.not. is_changed(i)) cycle
      call clear_part(page, 1, size(page))
      do k = 1, in_page
        n = (i - 1)*in_page + k
        if (n > pack_count) exit
        if (p(n)%address == 0) cycle
        at = (k - 1)*entry_size
        call copy_part(p(n)%hash, 1, page, at + 1, 32)
        call put_number(page, at + 33, p(n)%address)
        call put_number(page, at + 41, pack_sizes(n))
      end do
      address = -1
      n = min(in_page, pack_count - (i - 1)*in_page)
      call write_envelope(for_index, kind_packs, page(1:n*entry_size), address, hash, check)
      if (trouble /= 0) return
      page_address(i) = address
      call copy_part(hash, 1, page_hash, 32*i - 31, 32)
      is_changed(i) = .false.
    end do
  end subroutine write_pages

  subroutine put_pages(b, at)          ! page_entry bytes for each: hash and address
    character(len=1), intent(inout) :: b(:)
    integer, intent(in) :: at
    integer :: i
    do i = 1, page_count()
      call copy_part(page_hash, 32*i - 31, b, at + (i - 1)*page_entry + 1, 32)
      call put_number(b, at + (i - 1)*page_entry + 33, page_address(i))
    end do
  end subroutine put_pages

  subroutine read_page(line, is_done)  ! the next one, by its entry
    character(len=1), intent(in) :: line(:)
    logical, intent(out) :: is_done
    type(envelope) :: e
    integer :: i, k, n, at, count
    integer(int64) :: length, records
    i = page_count() + 1
    is_done = i <= page_limit
    if (is_done) call read_envelope(number_at(line, 33), kind_packs, e, page, is_done)
    if (is_done) is_done = mod(e%size, entry_size) == 0 .and. pack_count == (i - 1)*in_page
    if (.not. is_done) return
    call copy_part(line, 1, page_hash, 32*i - 31, 32)
    page_address(i) = number_at(line, 33)
    count = e%size/entry_size
    do k = count, 1, -1                ! the lowest free number is taken first
      n = (i - 1)*in_page + k
      at = (k - 1)*entry_size
      p(n)%address = number_at(page, at + 33)
      length = iand(number_at(page, at + 41), 4294967295_int64)
      records = ishft(number_at(page, at + 41), -32)
      is_done = p(n)%address >= 0 .and. length <= largest_content .and. &
                iand(records, 1073741823_int64) <= largest_content
      if (.not. is_done) return
      p(n)%size = int(length)
      call set_records(n, records)
      p(n)%alive = 0
      call copy_part(page, at + 1, p(n)%hash, 1, 32)
      if (p(n)%address > 0) cycle
      p(n)%next = free_number
      free_number = n
    end do
    pack_count = pack_count + count
  end subroutine read_page
end module packs
