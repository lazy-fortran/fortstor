! Objects in a bucket of an S3 server, such as Ceph or MinIO, over HTTP. Sources: Amazon S3 API reference, "Authenticating Requests:
! Using the Authorization Header (AWS Signature Version 4)", ListObjectsV2.
module s3
  use, intrinsic :: iso_fortran_env, only: int64
  use fortstd_hash, only: sha256_string
  use fortstd_status, only: status_t, status_fail, STD_ERR_ARGUMENT, STD_ERR_BUSY, STD_ERR_DENIED, STD_ERR_FORMAT, STD_ERR_IO, &
                            STD_ERR_NOT_FOUND, STD_ERR_UNSUPPORTED
  use fortstd_string, only: string_list_t
  use fortstd_system, only: time_now, time_sleep
  use fortstd_xml, only: xml_doc_t, xml_parse, xml_child, xml_next, xml_content, xml_is
  use fortweb_client, only: web_client_t, client_open, client_ask, client_close
  use fortweb_message, only: http_message_t
  use fortweb_url, only: url_t, url_parse, url_host, url_encode
  use envelopes, only: authenticate
  implicit none
  private
  public :: s3_bucket, s3_open, s3_end_with, s3_get, s3_put, s3_remove, s3_list, s3_signature, date_text

  type :: s3_bucket                    ! one connection, for one thread
    character(len=:), allocatable, private :: name, region, key, secret, host, urls
    type(web_client_t), private :: client
    logical, pointer, private :: is_over => null()   ! see s3_end_with
    integer, private :: gateway = 0    ! that is used, one of the addresses in urls
    integer :: attempts = 5            ! after a fault of server or line, with a pause that doubles
    integer(int64) :: limit = 300000000000_int64     ! nanoseconds for one attempt. 32 MiB take long on a slow line
  end type s3_bucket

  character(len=*), parameter :: signed = 'host;x-amz-content-sha256;x-amz-date'
  character(len=*), parameter :: signed_range = 'host;range;x-amz-content-sha256;x-amz-date'
  character(len=*), parameter :: space = 'http://s3.amazonaws.com/doc/2006-03-01/'
  integer(int64), parameter :: first_pause = 100000000_int64, connect_limit = 5000000000_int64
  integer(int64), parameter :: idle_limit = 20000000000_int64            ! without any byte. Then another gateway is asked
  ! Somebody waits for a part of an object, and it seldom takes a second. It is asked for once more so soon, not more often, since
  ! a server that has much to do gets all of these again
  integer(int64), parameter :: first_idle_limit = 4000000000_int64

  integer, volatile :: preferred = 1   ! gateway that nobody has seen failing since the others. All connections use the same

contains

  ! Connects with the first request. url: one address or several with blanks between them, which lead to the same buckets. If one does
  ! not answer, the next one is asked
  subroutine s3_open(b, url, name, region, key, secret, status)
    type(s3_bucket), intent(out) :: b
    character(len=*), intent(in) :: url, name, region, key, secret
    type(status_t), intent(out) :: status
    integer :: i
    if (name == '' .or. key == '' .or. secret == '') status = status_fail(STD_ERR_ARGUMENT, 'bucket, key or secret is missing')
    if (len(secret) > 60) status = status_fail(STD_ERR_ARGUMENT, 'the secret is too long')
    if (url == '') status = status_fail(STD_ERR_ARGUMENT, 'the address of the server is missing')
    if (.not. status%ok()) return
    b%urls = trim(adjustl(url))//' '
    b%name = name
    b%region = region
    b%key = key
    b%secret = secret
    do i = gateways(b), 1, -1          ! an error in any of them shows now
      call use_gateway(b, i, status)
      if (.not. status%ok()) return
    end do
  end subroutine s3_open

  subroutine s3_end_with(b, is_over)   ! a request that still sends ends when another thread sets it, and there is no other attempt
    type(s3_bucket), intent(inout) :: b
    logical, intent(in), target :: is_over
    b%is_over => is_over
    b%client%is_over => is_over
  end subroutine s3_end_with

  integer function gateways(b)
    type(s3_bucket), intent(in) :: b
    integer :: i
    gateways = 0
    do i = 2, len(b%urls)
      if (b%urls(i:i) == ' ' .and. b%urls(i - 1:i - 1) /= ' ') gateways = gateways + 1
    end do
  end function gateways

  subroutine use_gateway(b, n, status)
    type(s3_bucket), intent(inout) :: b
    integer, intent(in) :: n           ! counts from 1 and begins again behind the last one
    type(status_t), intent(out) :: status
    type(url_t) :: parts
    integer :: i, first, last
    b%gateway = mod(n - 1, gateways(b)) + 1
    last = 0
    do i = 1, b%gateway
      first = last + verify(b%urls(last + 1:), ' ')
      last = first + index(b%urls(first:), ' ') - 2
    end do
    call url_parse(b%urls(first:last), parts, status)
    if (.not. status%ok()) return
    if (parts%scheme /= 'http') status = status_fail(STD_ERR_UNSUPPORTED, 'only http is possible: '//b%urls(first:last))
    if (.not. status%ok()) return
    call url_host(parts%host, parts%port, b%host)
    call client_open(b%client, parts%host, parts%port)
    b%client%is_over => b%is_over
    b%client%connect_limit = connect_limit
  end subroutine use_gateway

  subroutine s3_get(b, object, body, status, first, last)        ! all of it, or the bytes from first to last, which count from 0
    type(s3_bucket), intent(inout) :: b
    character(len=*), intent(in) :: object
    character(len=:), allocatable, intent(out) :: body
    type(status_t), intent(out) :: status
    integer(int64), intent(in), optional :: first, last
    type(http_message_t) :: answer
    character(len=50) :: range
    range = ''
    if (present(first) .and. present(last)) write (range, '(a, i0, a, i0)') 'bytes=', first, '-', last
    call ask(b, 'GET', object, '', trim(range), '', answer, status)
    if (.not. status%ok()) return
    if (range /= '' .and. answer%status /= 206) then
      status = status_fail(STD_ERR_FORMAT, 'the server does not give a part of '//object)
      return
    end if
    call move_alloc(answer%body, body)
    if (.not. allocated(body)) body = ''
  end subroutine s3_get

  subroutine s3_put(b, object, body, status)         ! the object is there as a whole or not at all
    type(s3_bucket), intent(inout) :: b
    character(len=*), intent(in) :: object, body
    type(status_t), intent(out) :: status
    type(http_message_t) :: answer
    call ask(b, 'PUT', object, '', '', body, answer, status)
  end subroutine s3_put

  subroutine s3_remove(b, object, status)            ! no error if it is not there
    type(s3_bucket), intent(inout) :: b
    character(len=*), intent(in) :: object
    type(status_t), intent(out) :: status
    type(http_message_t) :: answer
    call ask(b, 'DELETE', object, '', '', '', answer, status)
  end subroutine s3_remove

  ! The next objects in the order of their names, at most 1000, whose names begin with prefix and come behind after
  subroutine s3_list(b, prefix, after, names, sizes, is_last, status)
    type(s3_bucket), intent(inout) :: b
    character(len=*), intent(in) :: prefix, after
    type(string_list_t), intent(out) :: names
    integer(int64), allocatable, intent(out) :: sizes(:)
    logical, intent(out) :: is_last
    type(status_t), intent(out) :: status
    type(http_message_t) :: answer
    type(xml_doc_t) :: list
    character(len=:), allocatable :: query, part, text
    integer :: node, error
    allocate (sizes(0))
    is_last = .true.
    query = 'list-type=2'              ! the values stand in the order of their names, as the signature wants them
    if (prefix /= '') then
      call url_encode(prefix, part)
      query = query//'&prefix='//part
    end if
    if (after /= '') then
      call url_encode(after, part)
      query = query//'&start-after='//part
    end if
    call ask(b, 'GET', '', query, '', '', answer, status)
    if (.not. status%ok()) return
    call xml_parse(answer%body, list, status)
    if (.not. status%ok()) return
    if (.not. xml_is(list, list%root, namespace(list), 'ListBucketResult')) then
      status = status_fail(STD_ERR_FORMAT, 'no list of objects')
      return
    end if
    text = xml_content(list, xml_child(list, list%root, namespace(list), 'IsTruncated'))
    is_last = text /= 'true'
    node = xml_child(list, list%root, namespace(list), 'Contents')
    do while (node > 0)
      if (xml_is(list, node, namespace(list), 'Contents')) then
        text = xml_content(list, xml_child(list, node, namespace(list), 'Key'))
        call names%push(text)
        text = xml_content(list, xml_child(list, node, namespace(list), 'Size'))
        sizes = [sizes, 0_int64]
        read (text, *, iostat=error) sizes(size(sizes))
        if (error /= 0) status = status_fail(STD_ERR_FORMAT, 'size of an object')
      end if
      node = xml_next(list, node)
    end do
  end subroutine s3_list

  function namespace(list) result(r)   ! Ceph and Amazon name theirs, some servers none
    use fortstd_xml, only: xml_ns_number
    type(xml_doc_t), intent(in) :: list
    integer :: r
    r = xml_ns_number(list, space)
  end function namespace

  ! ------ Requests

  subroutine ask(b, method, object, query, range, body, answer, status)
    type(s3_bucket), intent(inout) :: b
    character(len=*), intent(in) :: method, object, query, range, body
    type(http_message_t), intent(out) :: answer
    type(status_t), intent(out) :: status
    type(http_message_t) :: request
    type(status_t) :: next
    integer :: attempt
    integer(int64) :: pause
    logical :: is_reused
    pause = first_pause
    do attempt = 1, b%attempts
      is_reused = b%client%is_open
      if (.not. is_reused) call use_gateway(b, preferred, next)
      b%client%idle_limit = idle_limit
      if (attempt == 1 .and. range /= '') b%client%idle_limit = first_idle_limit
      call prepare(b, method, object, query, range, body, request)
      call client_ask(b%client, request, answer, status, b%limit)
      if (status%ok()) then
        if (answer%status < 500 .and. answer%status /= 429) exit
      end if
      call client_close(b%client)
      if (associated(b%is_over)) then
        if (b%is_over) exit
      end if
      if (attempt == 1 .and. .not. status%ok() .and. is_reused .and. status%code /= STD_ERR_BUSY) cycle  ! closed while it rested
      if (mod(preferred - 1, gateways(b)) + 1 == b%gateway) preferred = mod(b%gateway, gateways(b)) + 1
      if (attempt >= gateways(b) .and. attempt < b%attempts) call time_sleep(pause)
      if (attempt >= gateways(b)) pause = 2*pause
    end do
    if (.not. status%ok()) then        ! whatever the fault is, nobody has said that the object is not there
      status%code = STD_ERR_IO
      return
    end if
    if (answer%status >= 200 .and. answer%status < 300) return
    status = status_fail(STD_ERR_IO, 'S3 answers '//code(answer%status)//' to '//method//' '//object)
    if (answer%status == 403) status%code = STD_ERR_DENIED
    if (answer%status == 404) status%code = STD_ERR_NOT_FOUND
  end subroutine ask

  function code(n) result(r)
    integer, intent(in) :: n
    character(len=3) :: r
    write (r, '(i3)') n
  end function code

  subroutine prepare(b, method, object, query, range, body, request)
    type(s3_bucket), intent(in) :: b
    character(len=*), intent(in) :: method, object, query, range, body
    type(http_message_t), intent(out) :: request
    character(len=:), allocatable :: path, list
    character(len=64) :: hash
    character(len=16) :: date
    date = date_text(time_now())
    hash = sha256_string(body)
    call encode_path('/'//b%name//'/'//object, path)
    if (object == '') path = '/'//b%name
    request%method = method
    request%target = path
    if (query /= '') request%target = path//'?'//query
    if (range /= '') call request%set('range', range)
    call request%set('x-amz-content-sha256', hash)
    call request%set('x-amz-date', date)
    list = signed
    if (range /= '') list = signed_range
    call request%set('Authorization', 'AWS4-HMAC-SHA256 Credential='//b%key//'/'//date(1:8)//'/'//b%region// &
                     '/s3/aws4_request,SignedHeaders='//list//',Signature='// &
                     s3_signature(method, path, query, b%host, range, hash, date, b%region, b%secret))
    if (body /= '' .or. method == 'PUT') request%body = body
  end subroutine prepare

  subroutine encode_path(path, encoded)
    character(len=*), intent(in) :: path
    character(len=:), allocatable, intent(out) :: encoded
    character(len=:), allocatable :: part
    integer :: first, last
    encoded = ''
    first = 1
    do while (first <= len(path))
      last = index(path(first:), '/') + first - 2
      if (last < first - 1) last = len(path)
      call url_encode(path(first:last), part)
      encoded = encoded//part
      if (last < len(path)) encoded = encoded//'/'
      first = last + 2
    end do
  end subroutine encode_path

  ! ------ Signature

  function date_text(time) result(r)   ! 20130524T000000Z. time: nanoseconds since 1970
    integer(int64), intent(in) :: time
    character(len=16) :: r
    integer(int64) :: seconds, days, era, day, year, month
    seconds = time/1000000000
    days = seconds/86400 + 719468      ! since 1 March of the year 0. H. Hinnant, chrono-Compatible Low-Level Date Algorithms
    seconds = mod(seconds, 86400_int64)
    era = days/146097
    day = mod(days, 146097_int64)
    year = (day - day/1460 + day/36524 - day/146096)/365
    day = day - (365*year + year/4 - year/100)
    month = (5*day + 2)/153
    day = day - (153*month + 2)/5 + 1
    year = year + 400*era
    month = month + 3
    if (month > 12) year = year + 1
    if (month > 12) month = month - 12
    write (r, '(i4.4, 2i2.2, a, 3i2.2, a)') year, month, day, 'T', seconds/3600, mod(seconds/60, 60_int64), mod(seconds, 60_int64), &
      'Z'
  end function date_text

  function s3_signature(method, path, query, host, range, hash, date, region, secret) result(r)
    character(len=*), intent(in) :: method, path, query, host, range, hash, date, region, secret
    character(len=64) :: r
    character(len=1), parameter :: nl = achar(10)
    character(len=:), allocatable :: request, scope
    character(len=1) :: key(32)
    character(len=64) :: request_hash
    integer :: i
    request = method//nl//path//nl//query//nl//'host:'//host//nl
    if (range /= '') request = request//'range:'//range//nl
    request = request//'x-amz-content-sha256:'//hash//nl//'x-amz-date:'//date//nl//nl
    if (range == '') request = request//signed//nl//hash
    if (range /= '') request = request//signed_range//nl//hash
    request_hash = sha256_string(request)
    scope = date(1:8)//'/'//region//'/s3/aws4_request'
    call authenticate(letters('AWS4'//secret), letters(date(1:8)), key)
    call go_on(key, region)
    call go_on(key, 's3')
    call go_on(key, 'aws4_request')
    call go_on(key, 'AWS4-HMAC-SHA256'//nl//date//nl//scope//nl//request_hash)
    do i = 1, 32
      write (r(2*i - 1:2*i), '(z2.2)') ichar(key(i))
    end do
    do i = 1, 64
      if (r(i:i) >= 'A') r(i:i) = achar(iachar(r(i:i)) + 32)
    end do
  end function s3_signature

  subroutine go_on(key, text)
    character(len=1), intent(inout) :: key(32)
    character(len=*), intent(in) :: text
    character(len=1) :: next(32)
    call authenticate(key, letters(text), next)
    key = next
  end subroutine go_on

  pure function letters(text) result(r)
    character(len=*), intent(in) :: text
    character(len=1) :: r(len(text))
    integer :: i
    do i = 1, len(text)
      r(i) = text(i:i)
    end do
  end function letters
end module s3
