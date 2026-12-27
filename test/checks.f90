! What the test programs share. They are written in F1, so that F1 and gfortran translate the same text.
module checks
  implicit none
  private
  public :: check, note, fill, digits_of
  external :: put_byte, put_error_byte

contains

  subroutine check(is_right, what)     ! or the program ends here
    logical, intent(in) :: is_right
    character(len=*), intent(in) :: what
    integer :: i
    if (is_right) return
    do i = 1, len(what)
      call put_error_byte(ichar(what(i:i)))
    end do
    call put_error_byte(10)
    stop 1
  end subroutine check

  subroutine note(what)
    character(len=*), intent(in) :: what
    integer :: i
    do i = 1, len(what)
      call put_byte(ichar(what(i:i)))
    end do
    call put_byte(10)
  end subroutine note

  subroutine fill(b, digits)           ! with the bytes that these hexadecimal digits mean
    character(len=1), intent(inout) :: b(:)
    character(len=*), intent(in) :: digits
    character(len=16), parameter :: all = '0123456789abcdef'
    integer :: i
    do i = 1, len(digits)/2
      b(i) = achar(16*index(all, digits(2*i - 1:2*i - 1)) + index(all, digits(2*i:2*i)) - 17)
    end do
  end subroutine fill

  subroutine digits_of(b, digits)      ! at most 32 bytes
    character(len=1), intent(in) :: b(:)
    character(len=64), intent(out) :: digits
    character(len=16), parameter :: all = '0123456789abcdef'
    integer :: i, n
    digits = ' '
    do i = 1, size(b)
      n = ichar(b(i))
      digits(2*i - 1:2*i - 1) = all(n/16 + 1:n/16 + 1)
      digits(2*i:2*i) = all(mod(n, 16) + 1:mod(n, 16) + 1)
    end do
  end subroutine digits_of
end module checks
