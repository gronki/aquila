module aquila_c_binding

use iso_c_binding
use globals
implicit none

type, bind(c) :: buffer_descriptor_r32_t
   type(c_ptr) :: data
   integer(i64_k) :: rows, cols
end type

type, bind(c) :: error_status_t
   integer(c_int) :: status
   character(kind=c_char, len=1) :: message(128)
end type

! the numbers live in aquila_status.h, shared with the C and C++ side
#include "aquila_status.h"

integer(c_int), parameter :: status_ok = AQ_STATUS_OK
integer(c_int), parameter :: status_error = AQ_STATUS_ERROR
integer(c_int), parameter :: status_invalid_argument = AQ_STATUS_INVALID_ARGUMENT
integer(c_int), parameter :: status_insufficient_data = AQ_STATUS_INSUFFICIENT_DATA

contains

pure function check_err(err)
   type(error_status_t), intent(in) :: err
   logical :: check_err

   check_err = err%status /= status_ok
end function

pure subroutine reset_err(err)
   type(error_status_t), intent(inout), optional :: err

   if (.not. present(err)) return

   err % status = status_ok
   err % message(1) = achar(0, kind=c_char)
end subroutine

subroutine print_err(err)
   type(error_status_t) :: err
   character(len=128) :: err_buf

   call c_f_string(err%message, err_buf)

   select case (err%status)
   case (status_ok)
      return
   case(status_error)
      write (*, '(a,a)') 'error: ', trim(err_buf)
      return
   case default
      write (*, '(a,i0,a,a)') 'error (code=', err%status, '): ', trim(err_buf)
      return
   end select
end subroutine

pure subroutine set_err(err, code, msg)
   type(error_status_t), intent(inout) :: err
   integer(c_int), intent(in), optional :: code
   character(len=*), intent(in), optional :: msg

   if (present(code)) then
      err%status = code
   else
      err%status = status_error
   end if

   if (present(msg)) then
      call f_2c_string(msg, err%message, size(err%message))
   else
      err % message(1) = achar(0, kind=c_char)
   end if
end subroutine

function from_descriptor(descr)
   type(buffer_descriptor_r32_t), intent(in) :: descr
   real(buf_k), pointer, contiguous :: from_descriptor(:,:)
   integer(i64_k) :: arrshape(2)

   if (.not. c_associated(descr%data)) then
      nullify(from_descriptor)
      return
   end if

   arrshape(1) = descr%rows
   arrshape(2) = descr%cols

   call c_f_pointer(descr%data, from_descriptor, arrshape)
end function

function to_descriptor(arr) result(descr)
   real(buf_k), intent(in), target, contiguous :: arr(:,:)
   type(buffer_descriptor_r32_t) :: descr

   descr%data = c_loc(arr)
   descr%rows = size(arr, 1)
   descr%cols = size(arr, 2)
end function

subroutine c_f_string(c_str, f_str)
   character(kind=c_char, len=1), intent(in) :: c_str(*)
   character(kind=c_char, len=*), intent(out) :: f_str
   integer :: i, str_len

   str_len = len(f_str)

   i = 1
   do while (ichar(c_str(i)) /= 0 .and. i <= str_len)
      i = i + 1
   end do

   f_str = transfer(c_str(1:i-1), f_str)
   if (i <= str_len) f_str(i:str_len) = ""

end subroutine

! error handling through error_status_t: seterr_if sets the error when the
! condition holds, failed tests whether an error is set

pure subroutine seterr_if(check, err, code, msg)
   logical, intent(in) :: check
   type(error_status_t), intent(inout), optional :: err
   integer(c_int), intent(in) :: code
   character(len=*), intent(in) :: msg

   call reset_err(err)
   if (.not. check) return

   if (present(err)) then
      call set_err(err, code, msg)
      return
   end if

   error stop msg
end subroutine

pure function failed(err)
   type(error_status_t), intent(in), optional :: err
   logical :: failed

   failed = .false.
   if (.not. present(err)) return
   failed = err%status /= status_ok
end function

pure subroutine f_2c_string(f_str, c_str, n)
   character(kind=c_char, len=*), intent(in) :: f_str
   character(kind=c_char, len=1), intent(inout) :: c_str(n)
   integer, intent(in) :: n
   integer :: i, n_min

   n_min = min(n, len(f_str) + 1)

   do i = 1, n_min - 1
      c_str(i) = f_str(i:i)
   end do

   c_str(n_min) = achar(0, c_char)
end subroutine


end module
