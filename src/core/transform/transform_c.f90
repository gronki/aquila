module transform_c_binding

use transform_m
use transform_xyr_m
use transform_affine_m
use alignment_m
use iso_c_binding
use aquila_c_binding

implicit none

type, bind(C) :: transform_c_t
   character(kind=c_char, len=1) :: type(16)
   real(c_double) :: scale = 1
   integer(c_int) :: npar = 0
   real(c_double) :: vec(TRANSFORM_MAX_PAR) = 0
end type

contains

subroutine alloc_transform(typ_str, scale, f_tran, err)
   character(kind=c_char, len=*), intent(in) :: typ_str
   real(c_double), intent(in) :: scale
   class(transform_t), intent(out), allocatable :: f_tran
   type(error_status_t) :: err

   call reset_err(err)

   select case (typ_str)
   case ("xyr")
      f_tran = transform_xyr_t(scale)
   case ("affine")
      f_tran = transform_affine_t(scale)
   case default
      call set_err(err, code=status_invalid_argument, msg="unknown transform: " // trim(typ_str))
   end select
end subroutine

subroutine c_to_f_transform(c_tran, f_tran, err)
   type(transform_c_t), intent(in) :: c_tran
   class(transform_t), intent(out), allocatable :: f_tran
   type(error_status_t) :: err

   character(kind=c_char, len=15) :: typ_str
   integer :: npar

   call reset_err(err)

   call c_f_string(c_tran%type, typ_str)
   call alloc_transform(typ_str, c_tran%scale, f_tran, err)
   if (check_err(err)) return

   npar = f_tran%npar()
   if (npar /= c_tran % npar) then
      call set_err(err, code=status_invalid_argument, msg="wrong number of transform parameters")
      return
   end if
   f_tran%vec = c_tran%vec

end subroutine

subroutine f_to_c_transform(f_tran, c_tran, err)
   class(transform_t), intent(in) :: f_tran
   type(transform_c_t), intent(out) :: c_tran
   type(error_status_t) :: err

   character(kind=c_char, len=15) :: typ_str

   select type (f_tran)
   type is (transform_xyr_t)
      typ_str = "xyr"
   type is (transform_affine_t)
      typ_str = "affine"
   class default
      call set_err(err, code=status_invalid_argument, msg="unsupported transform.")
      return
   end select

   c_tran%type = transfer(trim(typ_str) // achar(0, kind=c_char), c_tran%type)
   c_tran%scale = f_tran%scale
   c_tran%npar = f_tran%npar()
   c_tran%vec = f_tran%vec

end subroutine

subroutine classic_align_c(lst0, n0, lst, n, align_method, params, txc, err) &
   bind(C, name="classic_align")

   integer(c_size_t), value :: n0, n
   type(source_t), intent(in) :: lst0(n0), lst(n)
   character(kind=c_char, len=1), intent(in) :: align_method(*)
   type(align_params_t), intent(in) :: params
   character(kind=c_char, len=16) :: align_method_f
   type(transform_c_t), intent(out) :: txc
   integer(c_int) :: errno
   type(error_status_t) :: err

   real(c_double) :: scale
   class(transform_t), allocatable :: tx

   errno = 0
   call reset_err(err)

   scale = sum((lst0%x)**2 + (lst0%y)**2)
   scale = sqrt(scale / n0)

   tx = transform_xyr_t(scale)

   call c_f_string(align_method, align_method_f)
   call classic_align(lst0, lst, align_method_f, params, tx, err)
   if (check_err(err)) return
   call f_to_c_transform(tx, txc, err)

end subroutine

end module
