! Compares AES-256-GCM with values that the Python package cryptography 51.0.1 (OpenSSL) computed, and with test case 16 of
! McGrew, Viega, The Galois/Counter Mode of Operation (NIST 2005). Changed bytes have to be refused.
program test_gcm
  use hashes, only: hash_state, start_hash, add_to_hash, end_hash
  use gcm, only: gcm_key, start_gcm, seal_bytes, open_bytes
  use checks, only: check, note, fill, digits_of
  implicit none
  type(gcm_key) :: k
  character(len=1) :: secret(32), nonce(12), header(128), bytes(65520), tag(16)
  integer :: i
  do i = 1, 32
    secret(i) = achar(i - 1)
  end do
  do i = 1, 12
    nonce(i) = achar(99 + i)
  end do
  do i = 1, 128
    header(i) = achar(i - 1)
  end do
  call start_gcm(k, secret)
  call compare(0, '0a13d3ebcd3fc36d18342fb74762fc5c', &
    'e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855')
  call compare(1, 'e55dde5bed83ffa5165fa042a1a5a990', &
    '44bd7ae60f478fae1061e11a7739f4b94d1daf917982d33b6fc8a01a63f89c21')
  call compare(15, '5ac768d530ccfe5352639535bf2a6c97', &
    'bc7d0b88db1fd71e38c820ddcc6542b5b92f0a4f76e05e937da807a70ce7a72f')
  call compare(16, '1abbca67f791d8fecf7576f227a17a9e', &
    'a850c67bf4e34884101c36b5c6cd286b9a41c4e5163877a64a53a5cc6a97a6e7')
  call compare(17, '8d45a462a19c05be11c25c741632f921', &
    '37b19ff453ab4acb077a1fec70aaf3c06902a0123542661d08fc421a36fd1b67')
  call compare(64, 'b5f32f3177b2994dd0f5779f6b4ecb1c', &
    'd4d98d7ff7468fdf4f96488be20cc6d0bdcdc6f4ff4bb47d0f34d80e5620b9a5')
  call compare(65, '31b48598bd3c1f39fde0dba099c49434', &
    'f7b2b791c638f1f6dfb64fa73dc67387bf4263c4c30331542fa16bebd4bfc224')
  call compare(1000, '7d62d8c8d3e291176019993be8099d56', &
    '830546675c27f6a3ace153c2ec34fedbca2247a300a39dd27cea8f3131fde29e')
  call compare(65392, '9f86c2a0f2695d98031c5327ff3f8d11', &
    'ef28042b9f2653a18c8b373ed915440a50315fd89fc2db780070ad29c8ea48ee')
  call compare(65520, 'aff8c5a9e30b753dae7809baeaa89ae1', &
    '9807237007e5e62a55f6b1be4da22b04c8297ac58f5960ca281eaf0e44ae3b60')
  call known_case()
  call note('AES-256-GCM is right')

contains

  subroutine compare(n, right_tag, right_hash)
    integer, intent(in) :: n
    character(len=32), intent(in) :: right_tag
    character(len=64), intent(in) :: right_hash
    type(hash_state) :: h
    character(len=64) :: hash, digits
    logical :: is_valid
    integer :: i
    do i = 1, n
      bytes(i) = achar(mod((i - 1)*7 + (i - 1)/256, 256))
    end do
    call seal_bytes(k, nonce, header, bytes(1:n), tag)
    call digits_of(tag, digits)
    call check(digits(1:32) == right_tag, 'tag')
    call start_hash(h)
    call add_to_hash(h, bytes(1:n))
    call end_hash(h, hash)
    call check(hash == right_hash, 'sealed bytes')
    if (n > 0) then
      bytes(n) = achar(ieor(ichar(bytes(n)), 1))
      call open_bytes(k, nonce, header, bytes(1:n), tag, is_valid)
      call check(.not. is_valid, 'a changed byte is refused')
      bytes(n) = achar(ieor(ichar(bytes(n)), 1))
    end if
    header(128) = achar(0)
    call open_bytes(k, nonce, header, bytes(1:n), tag, is_valid)
    call check(.not. is_valid, 'a changed header is refused')
    header(128) = achar(127)
    call open_bytes(k, nonce, header, bytes(1:n), tag, is_valid)
    call check(is_valid, 'right bytes are accepted')
    do i = 1, n
      call check(ichar(bytes(i)) == mod((i - 1)*7 + (i - 1)/256, 256), 'opened bytes')
    end do
  end subroutine compare

  subroutine known_case()
    character(len=1) :: b(60)
    character(len=64) :: digits
    integer :: i
    call fill(secret(1:16), 'feffe9928665731c6d6a8f9467308308')
    do i = 17, 32                      ! its two halves are equal
      secret(i) = secret(i - 16)
    end do
    call fill(nonce, 'cafebabefacedbaddecaf888')
    call fill(header, 'feedfacedeadbeeffeedfacedeadbeefabaddad2')
    call fill(b(1:32), 'd9313225f88406e5a55909c5aff5269a86a7a9531534f7da2e4c303d8a318a72')
    call fill(b(33:60), '1c3c0c95956809532fcf0e2449a6b525b16aedf5aa0de657ba637b39')
    call start_gcm(k, secret)
    call seal_bytes(k, nonce, header(1:20), b, tag)
    call digits_of(b(1:16), digits)
    call check(digits(1:32) == '522dc1f099567d07f47f37a32a84427d', 'bytes of the known case')
    call digits_of(tag, digits)
    call check(digits(1:32) == '76fc6ece0f4e1768cddf8853bb2d551b', 'tag of the known case')
  end subroutine known_case
end program test_gcm
