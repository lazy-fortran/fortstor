! The S3 client against test/s3/server.py, which checks each signature by itself and fails from time to time:
! test_s3 PORT FROZEN STOPPING, the last two are ports of test/s3/frozen.py
program test_s3
  use, intrinsic :: iso_fortran_env, only: int64
  use fortstd_status, only: status_t, STD_ERR_DENIED, STD_ERR_NOT_FOUND, STD_ERR_IO
  use fortstd_string, only: string_list_t
  use fortstd_system, only: time_steady
  use objects, only: open_objects, get_object, is_answering, object_failed, object_missing
  use s3, only: s3_bucket, s3_open, s3_end_with, s3_get, s3_put, s3_remove, s3_list, s3_signature, date_text
  implicit none
  character(len=*), parameter :: empty_hash = 'e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855'
  character(len=*), parameter :: secret = 'wJalrXUtnFEMI/K7MDENG/bPxRfiCYEXAMPLEKEY'
  integer(int64), parameter :: second = 1000000000
  type(s3_bucket) :: b, stranger
  type(status_t) :: status
  type(string_list_t) :: names
  character(len=:), allocatable :: body, content, after
  character(len=300) :: url
  character(len=40) :: name
  integer(int64), allocatable :: sizes(:)
  integer :: i, k, count
  logical :: is_last

  ! the two examples of the Amazon S3 API reference with these lists of signed headers
  call check(s3_signature('GET', '/test.txt', '', 'examplebucket.s3.amazonaws.com', 'bytes=0-9', empty_hash, '20130524T000000Z', &
    'us-east-1', secret) == 'f0e8bdb87c964420e857bd35b5d6ed310bd44f0170aba48dd91039c6036bdb41', 'signature of a part')
  call check(s3_signature('GET', '/', 'max-keys=2&prefix=J', 'examplebucket.s3.amazonaws.com', '', empty_hash, &
    '20130524T000000Z', 'us-east-1', secret) == '34b48302e7b5fa45bde8084f4b7868a86f0a534bc59db6670ed5711ef69dc6f7', &
    'signature of a list')
  call check(date_text(1369353600000000000_int64) == '20130524T000000Z', 'a date')
  call check(date_text(951782399000000000_int64) == '20000228T235959Z', 'the day before a leap day')
  call check(date_text(951782400000000000_int64) == '20000229T000000Z', 'a leap day')
  call check(date_text(1798761599000000000_int64) == '20261231T235959Z', 'the end of a year')

  call get_command_argument(1, url)
  call s3_open(b, 'http://127.0.0.1:'//trim(url), 'pages', 'default', 'some-key', secret, status)
  call check(status%ok(), 'open')
  allocate (character(len=3000000) :: content)
  do i = 1, len(content)
    content(i:i) = achar(mod(i*7919 + i/256, 256))   ! with all bytes, also 0
  end do
  call s3_put(b, 'some place/ä+b&c=d.pack', content, status)
  call check(status%ok(), 'write an object')
  call s3_get(b, 'some place/ä+b&c=d.pack', body, status)
  call check(status%ok(), 'read an object')
  call check(body == content, 'bytes of an object')
  call s3_get(b, 'some place/ä+b&c=d.pack', body, status, 1000_int64, 70000_int64)
  call check(status%ok() .and. body == content(1001:70001), 'a part of an object')
  call s3_put(b, 'empty', '', status)
  call check(status%ok(), 'write an empty object')
  call s3_get(b, 'empty', body, status)
  call check(status%ok() .and. len(body) == 0, 'read an empty object')
  call s3_get(b, 'nothing', body, status)
  call check(status%code == STD_ERR_NOT_FOUND, 'an object that is not there')

  do i = 1, 2345
    write (name, '(a, i5.5)') 'many/', i
    call s3_put(b, trim(name), content(1:mod(i, 100)), status)
    call check(status%ok(), 'one of many objects')
  end do
  count = 0
  after = ''
  do
    call s3_list(b, 'many/', after, names, sizes, is_last, status)
    call check(status%ok() .and. names%n == size(sizes), 'list')
    do k = 1, names%n
      count = count + 1
      write (name, '(a, i5.5)') 'many/', count
      call check(names%items(k)%s == name, 'name in a list')
      call check(sizes(k) == mod(count, 100), 'size in a list')
    end do
    if (is_last) exit
    after = names%items(names%n)%s
  end do
  call check(count == 2345, 'all objects are in the lists')
  call s3_list(b, 'some place/', '', names, sizes, is_last, status)
  call check(status%ok() .and. names%n == 1 .and. is_last, 'list of one object')
  call check(names%items(1)%s == 'some place/ä+b&c=d.pack' .and. sizes(1) == len(content), 'a name with other letters')
  call s3_remove(b, 'some place/ä+b&c=d.pack', status)
  call check(status%ok(), 'remove')
  call s3_remove(b, 'some place/ä+b&c=d.pack', status)
  call check(status%ok(), 'remove what is gone')
  call s3_list(b, 'some place/', '', names, sizes, is_last, status)
  call check(status%ok() .and. names%n == 0 .and. is_last, 'an empty list')

  call s3_open(stranger, 'http://127.0.0.1:'//trim(url), 'pages', 'default', 'some-key', 'another secret', status)
  call s3_get(stranger, 'empty', body, status)
  call check(status%code == STD_ERR_DENIED, 'another secret')
  ! nobody listens at the first address. The names are signed, so this also shows that each request is signed for its own gateway
  call s3_open(b, 'http://127.0.0.1:1  http://localhost:'//trim(url), 'pages', 'default', 'some-key', secret, status)
  call check(status%ok(), 'open with two gateways')
  call s3_get(b, 'empty', body, status)
  call check(status%ok() .and. len(body) == 0, 'the second gateway')
  call s3_open(b, 'http://127.0.0.1:1 http://127.0.0.1:1', 'pages', 'default', 'some-key', secret, status)
  call s3_get(b, 'empty', body, status)
  call check(.not. status%ok() .and. status%code /= STD_ERR_NOT_FOUND, 'no gateway answers')
  call s3_open(b, 'http://127.0.0.1:'//trim(url)//' https://127.0.0.1', 'pages', 'default', 'some-key', secret, status)
  call check(.not. status%ok(), 'https is refused as a second gateway')
  call s3_open(b, 'https://127.0.0.1', 'pages', 'default', 'some-key', secret, status)
  call check(.not. status%ok(), 'https is refused')

  call check(asked('http://127.0.0.1:1', 'some place/none') == object_failed .and. .not. is_answering, 'the bucket is gone')
  call check(asked('http://127.0.0.1:'//trim(url), 'some place/none') == object_missing .and. is_answering, 'it is back')
  call check_ended()
  call check_frozen()
  print '(a)', 'right: objects in a bucket'

contains

  integer function asked(gateway, name)              ! for an object
    character(len=*), intent(in) :: gateway, name
    character(len=1) :: bytes(1)
    logical :: is_open
    call open_objects(gateway, 'pages', 'default', 'some-key', secret, '', is_open)
    call check(is_open, 'open the objects')
    call get_object(name, 0_int64, bytes, asked)
  end function asked

  subroutine check_ended()             ! a program that ends does not wait for a large object, nor for other attempts
    logical, target :: is_over
    integer(int64) :: start
    is_over = .true.
    call s3_open(b, 'http://127.0.0.1:'//trim(url), 'pages', 'default', 'some-key', secret, status)
    call s3_end_with(b, is_over)
    start = time_steady()
    call s3_put(b, 'ended', repeat('x', 33554432), status)
    call check(status%code == STD_ERR_IO .and. time_steady() - start < second, 'an object that is given up')
    is_over = .false.
    call s3_get(b, 'ended', body, status)
    call check(status%code == STD_ERR_NOT_FOUND, 'no part of it is there')
    call s3_put(b, 'ended', 'whole', status)
    call check(status%ok(), 'another try')
  end subroutine check_ended

  subroutine check_frozen()            ! a gateway that keeps the connection, while the second one works
    character(len=:), allocatable :: large, gateways
    character(len=300) :: frozen
    integer(int64) :: start
    integer :: k
    allocate (character(len=16777216) :: large)
    do k = 1, len(large)
      large(k:k) = content(mod(k, len(content)) + 1:mod(k, len(content)) + 1)
    end do
    do k = 2, 3
      call get_command_argument(k, frozen)
      gateways = 'http://127.0.0.1:'//trim(frozen)//' http://127.0.0.1:'//trim(url)
      ! after the fault of the first gateway the second one is asked first
      if (k == 3) gateways = 'http://127.0.0.1:'//trim(url)//' http://127.0.0.1:'//trim(frozen)
      call s3_open(b, gateways, 'pages', 'default', 'some-key', secret, status)
      call check(status%ok(), 'open with a frozen gateway')
      if (k == 3) then                 ! small answers still come, so the connection is one that was used before
        call s3_get(b, 'empty', body, status)
        call check(status%ok(), 'a small object')
      end if
      start = time_steady()
      if (k == 2) call s3_put(b, 'large', large, status)
      if (k == 3) call s3_get(b, 'large', body, status)
      print '(a, f0.1)', 'seconds with a frozen gateway: ', 1d-9*(time_steady() - start)
      call check(status%ok(), 'a large object')
      call check(time_steady() - start < 25000000000_int64, 'the time until the other gateway is asked')
      call check(time_steady() - start > 15000000000_int64, 'the frozen gateway was not asked')
    end do
    call check(body == large, 'bytes of a large object')
    ! frozen is the gateway that stops each answer, and it is asked first again
    gateways = 'http://127.0.0.1:'//trim(frozen)//' http://127.0.0.1:'//trim(url)
    call s3_open(b, gateways, 'pages', 'default', 'some-key', secret, status)
    start = time_steady()
    call s3_get(b, 'large', body, status, 5_int64, 200004_int64)
    print '(a, f0.1)', 'seconds for a part: ', 1d-9*(time_steady() - start)
    call check(status%ok() .and. body == large(6:200005), 'a part of a large object')
    call check(time_steady() - start > 3*second, 'the first gateway was not asked')
    call check(time_steady() - start < 8*second, 'the time until a part is asked for again')
  end subroutine check_frozen

  subroutine check(is_right, what)
    logical, intent(in) :: is_right
    character(len=*), intent(in) :: what
    if (is_right) return
    if (allocated(status%message)) print '(a)', status%message
    print '(2a)', 'FAILS: ', what
    stop 1
  end subroutine check
end program test_s3
