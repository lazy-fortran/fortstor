! Compares Argon2id with values that the Python package cryptography 51.0.1 (OpenSSL) computed.
program test_argon2
  use, intrinsic :: iso_fortran_env, only: int64
  use argon2, only: derive_key
  use checks, only: check, note, digits_of
  implicit none
  character(len=1) :: password(32), salt(16), key(32)
  character(len=8), parameter :: word = 'password'
  character(len=64) :: digits
  integer(int64), allocatable :: m(:)
  integer :: i
  allocate (m(65536*128 + 384))
  do i = 1, 16
    if (i <= 8) password(i) = word(i:i)
    salt(i) = achar(i - 1)
  end do
  call derive_key(password, 8, salt, 1, 64, m, key)
  call digits_of(key, digits)
  call check(digits == '9c493022877348e034719bce110c99301e5d4d16acacc6a829000ff2044b1b0c', '1 pass over 64 KiB')
  call derive_key(password, 8, salt, 3, 65536, m, key)
  call digits_of(key, digits)
  call check(digits == 'def6fd068289b9a0cf1114f8e978a2c4dab6faef377d895b9c2d59fc93fc5653', '3 passes over 64 MiB')
  do i = 1, 32
    password(i) = achar(1)
    salt((i + 1)/2) = achar(2)
  end do
  call derive_key(password, 32, salt, 3, 32, m, key)
  call digits_of(key, digits)
  call check(digits == '30e0b44b7e23423b7282859ea36f02825b5828dde3c25f124d59d42d7235e132', '3 passes over 32 KiB')
  call note('Argon2id is right')
end program test_argon2
