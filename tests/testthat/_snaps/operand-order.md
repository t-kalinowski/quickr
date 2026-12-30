# arithmetic reads a binding before a later call replaces it

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(1)))
          change <- function() {
            x <<- 5
            1
          }
          x + change()
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, out_) bind(c)
        use iso_c_binding, only: c_double
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(in out) :: x
        real(c_double), intent(out) :: out_
        ! manifest end
      
      
      
        block
          real(c_double) :: btmp1_
          real(c_double) :: btmp2_
      
          btmp2_ = x
          call change(btmp1_)
          out_ = (btmp2_ + btmp1_)
        end block
      
        contains
          subroutine change(res)
            use iso_c_binding, only: c_double
            implicit none
      
            real(c_double), intent(out) :: res
      
            x = 5.0_c_double
            res = 1.0_c_double
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(double* const x__, double* const out___);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != REALSXP) {
          Rf_error("typeof(x) must be 'double', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        x = Rf_duplicate(x);
        SETCAR(_args, x);
        double* const x__ = REAL(x);
        const R_xlen_t x__len_ = Rf_xlength(x);
        
        if (x__len_ != 1)
          Rf_error("length(x) must be 1, not %0.f",
                    (double)x__len_);
        const R_xlen_t out___len_ = (1);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(x__, out___);
        
        UNPROTECT(1);
        return out_;
      }

# a compound array operand survives a nested write

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(n)))
          change <- function() {
            x[1L] <<- 7
            2
          }
          later <- function() change()
          (x + 1) * later() + x
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, out_, x__len_) bind(c)
        use iso_c_binding, only: c_double, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_ptrdiff_t), intent(in), value :: x__len_
      
        ! args
        real(c_double), intent(in out) :: x(x__len_)
        real(c_double), intent(out) :: out_(x__len_)
        ! manifest end
      
      
      
      
        block
          real(c_double) :: btmp1_
          real(c_double), allocatable :: btmp2_(:)
      
          allocate(btmp2_(x__len_))
          btmp2_ = ((x + 1.0_c_double))
          call later(btmp1_)
          out_ = ((btmp2_ * btmp1_) + x)
        end block
      
        contains
          subroutine change(res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(out) :: res
      
            x(1_c_int) = 7.0_c_double
            res = 2.0_c_double
          end subroutine
          subroutine later(res)
            use iso_c_binding, only: c_double
            implicit none
      
            real(c_double), intent(out) :: res
      
      
            block
              real(c_double) :: btmp1_
      
              call change(btmp1_)
              res = btmp1_
            end block
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(
        double* const x__,
        double* const out___,
        const R_xlen_t x__len_);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != REALSXP) {
          Rf_error("typeof(x) must be 'double', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        x = Rf_duplicate(x);
        SETCAR(_args, x);
        double* const x__ = REAL(x);
        const R_xlen_t x__len_ = Rf_xlength(x);
        
        const R_xlen_t out___len_ = x__len_;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(x__, out___, x__len_);
        
        UNPROTECT(1);
        return out_;
      }

# a transposed operand is read before the other matrix is computed

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(2, 2)))
          change <- function() {
            x[1L, 1L] <<- 9
            x
          }
          t(x) %*% change()
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, out_) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(in out) :: x(2, 2)
        real(c_double), intent(out) :: out_(2, 2)
        ! manifest end
      
      
      
        block
          real(c_double) :: btmp1_(2, 2)
          real(c_double) :: btmp2_(2, 2)
      
          btmp2_ = x
          call change(btmp1_)
      call dgemm('T','N', int(2, kind=c_int), int(2, kind=c_int), int(2, kind=c_int), 1.0_c_double, btmp2_, int(2, kind=c_int), btmp1_,&
      & int(2, kind=c_int), 0.0_c_double, out_, int(2, kind=c_int))
        end block
      
        contains
          subroutine change(res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(out) :: res(:, :)
      
            x(1_c_int, 1_c_int) = 9.0_c_double
            res = x
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(double* const x__, double* const out___);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != REALSXP) {
          Rf_error("typeof(x) must be 'double', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        x = Rf_duplicate(x);
        SETCAR(_args, x);
        double* const x__ = REAL(x);
        const int* const x__dim_ = ({
        SEXP dim_ = Rf_getAttrib(x, R_DimSymbol);
        if (Rf_length(dim_) != 2) Rf_error(
          "x must be a 2D-array, but length(dim(x)) is %i",
          (int) Rf_length(dim_));
        INTEGER(dim_);});
        const int x__dim_1_ = x__dim_[0];
        const int x__dim_2_ = x__dim_[1];
        
        if (x__dim_1_ != 2)
          Rf_error("dim(x)[1] must be 2, not %0.f",
                    (double)x__dim_1_);
        if (x__dim_2_ != 2)
          Rf_error("dim(x)[2] must be 2, not %0.f",
                    (double)x__dim_2_);
        const R_xlen_t out___len_ = (2) * (2);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        {
          const SEXP _dim_sexp = PROTECT(Rf_allocVector(INTSXP, 2));
          int* const _dim = INTEGER(_dim_sexp);
          _dim[0] = 2;
          _dim[1] = 2;
          Rf_dimgets(out_, _dim_sexp);
        }
        
        fn(x__, out___);
        
        UNPROTECT(2);
        return out_;
      }

# a stored operand and an unrelated array stay in place

    Code
      fn
    Output
      function(x, y) {
          declare(type(x = double(n)), type(y = double(n)))
          twice <- function(v) v * 2
          change <- function() {
            x[1L] <<- 9
            1
          }
          twice(x) + y + change()
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, y, out_, x__len_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_null_char, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_ptrdiff_t), intent(in), value :: x__len_
      
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        real(c_double), intent(in out) :: x(x__len_)
        real(c_double), intent(in) :: y(x__len_)
        real(c_double), intent(out) :: out_(x__len_)
        ! manifest end
      
      
      
      
        block
          real(c_double), allocatable :: btmp1_(:)
          real(c_double) :: btmp2_
      
          allocate(btmp1_(size(x, 1, kind=c_ptrdiff_t)))
          call twice(x, btmp1_)
          if (quickr_err_msg(1) /= c_null_char) return
          if (size(btmp1_, kind=c_ptrdiff_t) /= size(y, kind=c_ptrdiff_t)) then
      call quickr_set_error_msg("elementwise vector operations require equal lengths or a scalar operand; R-style recycling is not&
      & supported")
            return
          end if
          call change(btmp2_)
          out_ = ((btmp1_ + y) + btmp2_)
        end block
      
        contains
          subroutine twice(v, res)
            use iso_c_binding, only: c_double, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(in) :: v(:)
            real(c_double), intent(out) :: res(:)
      
      
            if (size((v * 2.0_c_double), 1, kind=c_ptrdiff_t) /= size(res, 1, kind=c_ptrdiff_t)) then
              call quickr_set_error_msg("closure result shape does not match output shape")
              return
            end if
            res = (v * 2.0_c_double)
          end subroutine
          subroutine change(res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(out) :: res
      
            x(1_c_int) = 9.0_c_double
            res = 1.0_c_double
          end subroutine
          subroutine quickr_set_error_msg(msg)
            character(len=*), intent(in) :: msg
            integer :: i
            integer :: n
            if (quickr_err_msg(1) == c_null_char) then
              n = min(len(msg), 256 - 1)
              quickr_err_msg(1:n) = [(msg(i:i), i = 1, n)]
              quickr_err_msg(n + 1) = c_null_char
            end if
          end subroutine quickr_set_error_msg
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(
        double* const x__,
        const double* const y__,
        double* const out___,
        const R_xlen_t x__len_,
        char* quickr_err_msg);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != REALSXP) {
          Rf_error("typeof(x) must be 'double', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        x = Rf_duplicate(x);
        SETCAR(_args, x);
        double* const x__ = REAL(x);
        const R_xlen_t x__len_ = Rf_xlength(x);
        
        // y
        _args = CDR(_args);
        SEXP y = CAR(_args);
        if (TYPEOF(y) != REALSXP) {
          Rf_error("typeof(y) must be 'double', not '%s'", Rf_type2char(TYPEOF(y)));
        }
        const double* const y__ = REAL(y);
        const R_xlen_t y__len_ = Rf_xlength(y);
        
        if (x__len_ != y__len_)
          Rf_error("length(y) must equal length(x),"
                   " but are %0.f and %0.f",
                    (double)y__len_, (double)x__len_);
        const R_xlen_t out___len_ = x__len_;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(
          x__,
          y__,
          out___,
          x__len_,
          quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        UNPROTECT(1);
        return out_;
      }

# numeric reductions preserve named arguments before later calls

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(1)))
          change <- function() {
            x <<- x + 1
            3
          }
          c(
            sum(x, change()),
            prod(x, change()),
            min(x, change()),
            max(x, change()),
            sum(x, 1) + change()
          )
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, out_) bind(c)
        use iso_c_binding, only: c_double
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(in out) :: x
        real(c_double), intent(out) :: out_(5)
        ! manifest end
      
      
      
        block
          real(c_double) :: btmp1_
          real(c_double) :: btmp2_
          real(c_double) :: btmp3_
          real(c_double) :: btmp4_
          real(c_double) :: btmp5_
          real(c_double) :: btmp6_
          real(c_double) :: btmp7_
          real(c_double) :: btmp8_
          real(c_double) :: btmp9_
          real(c_double) :: btmp10_
      
          btmp2_ = x
          call change(btmp1_)
          btmp4_ = x
          call change(btmp3_)
          btmp6_ = x
          call change(btmp5_)
          btmp8_ = x
          call change(btmp7_)
          btmp10_ = (x + 1.0_c_double)
          call change(btmp9_)
          out_ = [ (btmp2_ + btmp1_), (btmp4_ * btmp3_), min(btmp6_, btmp5_), max(btmp8_, btmp7_), (btmp10_ + btmp9_) ]
        end block
      
        contains
          subroutine change(res)
            use iso_c_binding, only: c_double
            implicit none
      
            real(c_double), intent(out) :: res
      
            x = (x + 1.0_c_double)
            res = 3.0_c_double
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(double* const x__, double* const out___);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != REALSXP) {
          Rf_error("typeof(x) must be 'double', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        x = Rf_duplicate(x);
        SETCAR(_args, x);
        double* const x__ = REAL(x);
        const R_xlen_t x__len_ = Rf_xlength(x);
        
        if (x__len_ != 1)
          Rf_error("length(x) must be 1, not %0.f",
                    (double)x__len_);
        const R_xlen_t out___len_ = 5;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(x__, out___);
        
        UNPROTECT(1);
        return out_;
      }

# logical reductions read their arguments before later writes

    Code
      fn
    Output
      function(x) {
          declare(type(x = logical(1)))
          change <- function() {
            x <<- !x
            FALSE
          }
          c(any(x, change()), all(x, !change()))
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, out_) bind(c)
        use iso_c_binding, only: c_int
        implicit none
      
        ! manifest start
        ! args
        integer(c_int), intent(in out) :: x ! logical
        integer(c_int), intent(out) :: out_(2) ! logical
        ! manifest end
      
      
      
        block
          logical :: btmp1_ ! logical
          logical :: btmp2_ ! logical
          logical :: btmp3_ ! logical
          logical :: btmp4_ ! logical
      
          btmp2_ = (x/=0)
          call change(btmp1_)
          btmp4_ = (x/=0)
          call change(btmp3_)
          out_ = [ (btmp2_ .or. btmp1_), (btmp4_ .and. (.not. btmp3_)) ]
        end block
      
        contains
          subroutine change(res)
            implicit none
      
            logical, intent(out) :: res ! logical
      
            x = (.not. (x/=0))
            res = .false.
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(int* const x__, int* const out___);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != LGLSXP) {
          Rf_error("typeof(x) must be 'logical', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        x = Rf_duplicate(x);
        SETCAR(_args, x);
        int* const x__ = LOGICAL(x);
        const R_xlen_t x__len_ = Rf_xlength(x);
        
        if (x__len_ != 1)
          Rf_error("length(x) must be 1, not %0.f",
                    (double)x__len_);
        const R_xlen_t out___len_ = 2;
        SEXP out_ = PROTECT(Rf_allocVector(LGLSXP, out___len_));
        int* out___ = LOGICAL(out_);
        
        fn(x__, out___);
        
        UNPROTECT(1);
        return out_;
      }

# matrix calls read their first input before a later write

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(2, 2)))
          change <- function() {
            x[1L, 1L] <<- x[1L, 1L] + 1
            x
          }
          cbind(crossprod(x, change()), tcrossprod(x, change()))
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, out_) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(in out) :: x(2, 2)
        real(c_double), intent(out) :: out_(2, 4)
        ! manifest end
      
      
      
        block
          real(c_double) :: btmp1_(2, 2)
          real(c_double) :: btmp2_(2, 2)
          real(c_double) :: btmp3_(2, 2)
          real(c_double) :: btmp4_(2, 2)
          real(c_double) :: btmp5_(2, 2)
          real(c_double) :: btmp6_(2, 2)
      
          btmp2_ = x
          call change(btmp1_)
      call dgemm('T','N', int(2, kind=c_int), int(2, kind=c_int), int(2, kind=c_int), 1.0_c_double, btmp2_, int(2, kind=c_int), btmp1_,&
      & int(2, kind=c_int), 0.0_c_double, btmp3_, int(2, kind=c_int))
          btmp5_ = x
          call change(btmp4_)
      call dgemm('N','T', int(2, kind=c_int), int(2, kind=c_int), int(2, kind=c_int), 1.0_c_double, btmp5_, int(2, kind=c_int), btmp4_,&
      & int(2, kind=c_int), 0.0_c_double, btmp6_, int(2, kind=c_int))
          out_ = reshape([btmp3_, btmp6_], [int(2), int(4)])
        end block
      
        contains
          subroutine change(res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(out) :: res(:, :)
      
            x(1_c_int, 1_c_int) = (x(1_c_int, 1_c_int) + 1.0_c_double)
            res = x
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(double* const x__, double* const out___);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != REALSXP) {
          Rf_error("typeof(x) must be 'double', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        x = Rf_duplicate(x);
        SETCAR(_args, x);
        double* const x__ = REAL(x);
        const int* const x__dim_ = ({
        SEXP dim_ = Rf_getAttrib(x, R_DimSymbol);
        if (Rf_length(dim_) != 2) Rf_error(
          "x must be a 2D-array, but length(dim(x)) is %i",
          (int) Rf_length(dim_));
        INTEGER(dim_);});
        const int x__dim_1_ = x__dim_[0];
        const int x__dim_2_ = x__dim_[1];
        
        if (x__dim_1_ != 2)
          Rf_error("dim(x)[1] must be 2, not %0.f",
                    (double)x__dim_1_);
        if (x__dim_2_ != 2)
          Rf_error("dim(x)[2] must be 2, not %0.f",
                    (double)x__dim_2_);
        const R_xlen_t out___len_ = (2) * (4);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        {
          const SEXP _dim_sexp = PROTECT(Rf_allocVector(INTSXP, 2));
          int* const _dim = INTEGER(_dim_sexp);
          _dim[0] = 2;
          _dim[1] = 4;
          Rf_dimgets(out_, _dim_sexp);
        }
        
        fn(x__, out___);
        
        UNPROTECT(2);
        return out_;
      }

# solves preserve the coefficient matrix while computing the right hand side

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(2, 2)))
          change <- function() {
            x[1L, 1L] <<- x[1L, 1L] + 1
            x
          }
          cbind(
            solve(x, change()),
            qr.solve(x, change()),
            forwardsolve(x, change()),
            backsolve(x, change())
          )
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, out_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_int, c_null_char
        implicit none
      
        ! manifest start
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        real(c_double), intent(in out) :: x(2, 2)
        real(c_double), intent(out) :: out_(2, 8)
        ! manifest end
      
      
      
        block
          real(c_double) :: btmp1_(2, 2)
          real(c_double) :: btmp2_(2, 2)
          real(c_double) :: btmp3_(2, 2)
          real(c_double) :: btmp4_(2, 2)
          integer(c_int) :: btmp5_(2)
          integer(c_int) :: btmp6_
          real(c_double) :: btmp7_(2, 2)
          real(c_double) :: btmp8_(2, 2)
          real(c_double) :: btmp9_(2, 2)
          real(c_double) :: btmp10_(2, 2)
          real(c_double) :: btmp11_(2)
          integer(c_int) :: btmp12_(2)
          real(c_double) :: btmp13_(2, 2)
          integer(c_int) :: btmp14_
          integer(c_int) :: btmp15_
          real(c_double) :: btmp16_(2, 2)
          integer(c_int) :: btmp17_
          real(c_double) :: btmp18_(2, 2)
          integer(c_int) :: btmp19_
          integer(c_int) :: btmp20_
          real(c_double) :: btmp21_(2, 2)
          real(c_double) :: btmp22_(2, 2)
          real(c_double) :: btmp23_(2, 2)
          real(c_double) :: btmp24_(2, 2)
          real(c_double) :: btmp25_(2, 2)
          real(c_double) :: btmp26_(2, 2)
      
          btmp2_ = x
          call change(btmp1_)
          btmp3_ = btmp2_
          btmp4_ = btmp1_
          call dgesv(int(2, kind=c_int), int(2, kind=c_int), btmp3_, int(2, kind=c_int), btmp5_, btmp4_, int(2, kind=c_int), btmp6_)
          if (btmp6_ > 0_c_int) then
            call quickr_set_error_msg("Lapack routine dgesv: system is exactly singular")
            return
          end if
          if (btmp6_ < 0_c_int) then
            call quickr_set_error_msg("Lapack routine dgesv: illegal argument")
            return
          end if
          btmp8_ = x
          call change(btmp7_)
          btmp9_ = btmp8_
          btmp10_ = 0.0_c_double
          btmp10_(1:2, 1:2) = btmp7_
          do btmp15_ = 1_c_int, int(2, kind=c_int)
            btmp12_(btmp15_) = btmp15_
          end do
      call dqrdc2(btmp9_, int(2, kind=c_int), int(2, kind=c_int), int(2, kind=c_int), 1e-07_c_double, btmp14_, btmp11_, btmp12_, btmp13_)
          if (btmp14_ < int(2, kind=c_int)) then
            call quickr_set_error_msg("rank deficient matrix in qr.solve")
            return
          end if
          btmp16_ = 0.0_c_double
          call dqrcf(btmp9_, int(2, kind=c_int), btmp14_, btmp11_, btmp10_, int(2, kind=c_int), btmp16_, btmp17_)
          if (btmp17_ /= 0_c_int) then
            call quickr_set_error_msg("exact singularity in 'qr.coef'")
            return
          end if
          btmp18_ = 0.0_c_double
          do btmp20_ = 1_c_int, int(2, kind=c_int)
            do btmp19_ = 1_c_int, btmp14_
              btmp18_(btmp12_(btmp19_), btmp20_) = btmp16_(btmp19_, btmp20_)
            end do
          end do
          btmp22_ = x
          call change(btmp21_)
          btmp23_ = btmp21_
      call dtrsm('L', 'L', 'N', 'N', int(2, kind=c_int), int(2, kind=c_int), 1.0_c_double, btmp22_, int(2, kind=c_int), btmp23_, int(2,&
      & kind=c_int))
          btmp25_ = x
          call change(btmp24_)
          btmp26_ = btmp24_
      call dtrsm('L', 'U', 'N', 'N', int(2, kind=c_int), int(2, kind=c_int), 1.0_c_double, btmp25_, int(2, kind=c_int), btmp26_, int(2,&
      & kind=c_int))
          out_ = reshape([btmp4_, btmp18_, btmp23_, btmp26_], [int(2), int(8)])
        end block
      
        contains
          subroutine change(res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(out) :: res(:, :)
      
            x(1_c_int, 1_c_int) = (x(1_c_int, 1_c_int) + 1.0_c_double)
            res = x
          end subroutine
          subroutine quickr_set_error_msg(msg)
            character(len=*), intent(in) :: msg
            integer :: i
            integer :: n
            if (quickr_err_msg(1) == c_null_char) then
              n = min(len(msg), 256 - 1)
              quickr_err_msg(1:n) = [(msg(i:i), i = 1, n)]
              quickr_err_msg(n + 1) = c_null_char
            end if
          end subroutine quickr_set_error_msg
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(
        double* const x__,
        double* const out___,
        char* quickr_err_msg);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != REALSXP) {
          Rf_error("typeof(x) must be 'double', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        x = Rf_duplicate(x);
        SETCAR(_args, x);
        double* const x__ = REAL(x);
        const int* const x__dim_ = ({
        SEXP dim_ = Rf_getAttrib(x, R_DimSymbol);
        if (Rf_length(dim_) != 2) Rf_error(
          "x must be a 2D-array, but length(dim(x)) is %i",
          (int) Rf_length(dim_));
        INTEGER(dim_);});
        const int x__dim_1_ = x__dim_[0];
        const int x__dim_2_ = x__dim_[1];
        
        if (x__dim_1_ != 2)
          Rf_error("dim(x)[1] must be 2, not %0.f",
                    (double)x__dim_1_);
        if (x__dim_2_ != 2)
          Rf_error("dim(x)[2] must be 2, not %0.f",
                    (double)x__dim_2_);
        const R_xlen_t out___len_ = (2) * (8);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        {
          const SEXP _dim_sexp = PROTECT(Rf_allocVector(INTSXP, 2));
          int* const _dim = INTEGER(_dim_sexp);
          _dim[0] = 2;
          _dim[1] = 8;
          Rf_dimgets(out_, _dim_sexp);
        }
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(x__, out___, quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        UNPROTECT(2);
        return out_;
      }

# outer products preserve an input across a call

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(2)))
          change <- function() {
            x[1L] <<- x[1L] + 1
            x
          }
          cbind(outer(x, change()), x %o% change())
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, out_) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(in out) :: x(2)
        real(c_double), intent(out) :: out_(2, 4)
        ! manifest end
      
      
      
        block
          real(c_double) :: btmp1_(2)
          real(c_double) :: btmp2_(2)
          real(c_double) :: btmp3_(2, 2)
          real(c_double) :: btmp4_(2)
          real(c_double) :: btmp5_(2)
          real(c_double) :: btmp6_(2, 2)
      
          btmp2_ = x
          call change(btmp1_)
          btmp3_ = 0.0_c_double
          call dger(int(2, kind=c_int), int(2, kind=c_int), 1.0_c_double, btmp2_, 1_c_int, btmp1_, 1_c_int, btmp3_, int(2, kind=c_int))
          btmp5_ = x
          call change(btmp4_)
          btmp6_ = 0.0_c_double
          call dger(int(2, kind=c_int), int(2, kind=c_int), 1.0_c_double, btmp5_, 1_c_int, btmp4_, 1_c_int, btmp6_, int(2, kind=c_int))
          out_ = reshape([btmp3_, btmp6_], [int(2), int(4)])
        end block
      
        contains
          subroutine change(res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(out) :: res(:)
      
            x(1_c_int) = (x(1_c_int) + 1.0_c_double)
            res = x
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(double* const x__, double* const out___);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != REALSXP) {
          Rf_error("typeof(x) must be 'double', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        x = Rf_duplicate(x);
        SETCAR(_args, x);
        double* const x__ = REAL(x);
        const R_xlen_t x__len_ = Rf_xlength(x);
        
        if (x__len_ != 2)
          Rf_error("length(x) must be 2, not %0.f",
                    (double)x__len_);
        const R_xlen_t out___len_ = (2) * (4);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        {
          const SEXP _dim_sexp = PROTECT(Rf_allocVector(INTSXP, 2));
          int* const _dim = INTEGER(_dim_sexp);
          _dim[0] = 2;
          _dim[1] = 4;
          Rf_dimgets(out_, _dim_sexp);
        }
        
        fn(x__, out___);
        
        UNPROTECT(2);
        return out_;
      }

# qr.solve forces the tolerance between the matrix and right hand side

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(2, 2)))
          change <- function() {
            x[1L, 1L] <<- 8
            1e-7
          }
          qr.solve(x, x, tol = change())
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, out_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_int, c_null_char
        implicit none
      
        ! manifest start
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        real(c_double), intent(in out) :: x(2, 2)
        real(c_double), intent(out) :: out_(2, 2)
        ! manifest end
      
      
      
        block
          real(c_double) :: btmp1_
          real(c_double) :: btmp2_(2, 2)
          real(c_double) :: btmp3_(2, 2)
          real(c_double) :: btmp4_(2, 2)
          real(c_double) :: btmp5_(2)
          integer(c_int) :: btmp6_(2)
          real(c_double) :: btmp7_(2, 2)
          integer(c_int) :: btmp8_
          integer(c_int) :: btmp9_
          real(c_double) :: btmp10_(2, 2)
          integer(c_int) :: btmp11_
          integer(c_int) :: btmp12_
          integer(c_int) :: btmp13_
      
          btmp2_ = x
          call change(btmp1_)
          btmp3_ = btmp2_
          btmp4_ = 0.0_c_double
          btmp4_(1:2, 1:2) = x
          do btmp9_ = 1_c_int, int(2, kind=c_int)
            btmp6_(btmp9_) = btmp9_
          end do
          call dqrdc2(btmp3_, int(2, kind=c_int), int(2, kind=c_int), int(2, kind=c_int), btmp1_, btmp8_, btmp5_, btmp6_, btmp7_)
          if (btmp8_ < int(2, kind=c_int)) then
            call quickr_set_error_msg("rank deficient matrix in qr.solve")
            return
          end if
          btmp10_ = 0.0_c_double
          call dqrcf(btmp3_, int(2, kind=c_int), btmp8_, btmp5_, btmp4_, int(2, kind=c_int), btmp10_, btmp11_)
          if (btmp11_ /= 0_c_int) then
            call quickr_set_error_msg("exact singularity in 'qr.coef'")
            return
          end if
          out_ = 0.0_c_double
          do btmp13_ = 1_c_int, int(2, kind=c_int)
            do btmp12_ = 1_c_int, btmp8_
              out_(btmp6_(btmp12_), btmp13_) = btmp10_(btmp12_, btmp13_)
            end do
          end do
        end block
      
        contains
          subroutine change(res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(out) :: res
      
            x(1_c_int, 1_c_int) = 8.0_c_double
            res = 1e-07_c_double
          end subroutine
          subroutine quickr_set_error_msg(msg)
            character(len=*), intent(in) :: msg
            integer :: i
            integer :: n
            if (quickr_err_msg(1) == c_null_char) then
              n = min(len(msg), 256 - 1)
              quickr_err_msg(1:n) = [(msg(i:i), i = 1, n)]
              quickr_err_msg(n + 1) = c_null_char
            end if
          end subroutine quickr_set_error_msg
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(
        double* const x__,
        double* const out___,
        char* quickr_err_msg);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != REALSXP) {
          Rf_error("typeof(x) must be 'double', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        x = Rf_duplicate(x);
        SETCAR(_args, x);
        double* const x__ = REAL(x);
        const int* const x__dim_ = ({
        SEXP dim_ = Rf_getAttrib(x, R_DimSymbol);
        if (Rf_length(dim_) != 2) Rf_error(
          "x must be a 2D-array, but length(dim(x)) is %i",
          (int) Rf_length(dim_));
        INTEGER(dim_);});
        const int x__dim_1_ = x__dim_[0];
        const int x__dim_2_ = x__dim_[1];
        
        if (x__dim_1_ != 2)
          Rf_error("dim(x)[1] must be 2, not %0.f",
                    (double)x__dim_1_);
        if (x__dim_2_ != 2)
          Rf_error("dim(x)[2] must be 2, not %0.f",
                    (double)x__dim_2_);
        const R_xlen_t out___len_ = (2) * (2);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        {
          const SEXP _dim_sexp = PROTECT(Rf_allocVector(INTSXP, 2));
          int* const _dim = INTEGER(_dim_sexp);
          _dim[0] = 2;
          _dim[1] = 2;
          Rf_dimgets(out_, _dim_sexp);
        }
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(x__, out___, quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        UNPROTECT(2);
        return out_;
      }

# a subscript reads the array before computing the index or mask

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(n)))
          first <- function() {
            x[1L] <<- 5
            1L
          }
          positive <- function() {
            x[1L] <<- 8
            x > 0
          }
          c(x[first()], sum(x[positive()]))
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, out_, x__len_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_int, c_null_char, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_ptrdiff_t), intent(in), value :: x__len_
      
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        real(c_double), intent(in out) :: x(x__len_)
        real(c_double), intent(out) :: out_(2)
        ! manifest end
      
      
      
      
        block
          integer(c_int) :: btmp1_
          real(c_double), allocatable :: btmp2_(:)
          logical, allocatable :: btmp3_(:) ! logical
          real(c_double), allocatable :: btmp4_(:)
      
          allocate(btmp2_(x__len_))
          allocate(btmp4_(x__len_))
          btmp2_ = x
          call first(btmp1_)
          btmp4_ = x
          allocate(btmp3_(size(x, 1, kind=c_ptrdiff_t)))
          call positive(btmp3_)
          if (quickr_err_msg(1) /= c_null_char) return
          out_ = [ btmp2_(btmp1_), sum(btmp4_, mask = btmp3_) ]
        end block
      
        contains
          subroutine first(res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            integer(c_int), intent(out) :: res
      
            x(1_c_int) = 5.0_c_double
            res = 1_c_int
          end subroutine
          subroutine positive(res)
            use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
            implicit none
      
            logical, intent(out) :: res(:) ! logical
      
            x(1_c_int) = 8.0_c_double
            if (size((x > 0.0_c_double), 1, kind=c_ptrdiff_t) /= size(res, 1, kind=c_ptrdiff_t)) then
              call quickr_set_error_msg("closure result shape does not match output shape")
              return
            end if
            res = (x > 0.0_c_double)
          end subroutine
          subroutine quickr_set_error_msg(msg)
            character(len=*), intent(in) :: msg
            integer :: i
            integer :: n
            if (quickr_err_msg(1) == c_null_char) then
              n = min(len(msg), 256 - 1)
              quickr_err_msg(1:n) = [(msg(i:i), i = 1, n)]
              quickr_err_msg(n + 1) = c_null_char
            end if
          end subroutine quickr_set_error_msg
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(
        double* const x__,
        double* const out___,
        const R_xlen_t x__len_,
        char* quickr_err_msg);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != REALSXP) {
          Rf_error("typeof(x) must be 'double', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        x = Rf_duplicate(x);
        SETCAR(_args, x);
        double* const x__ = REAL(x);
        const R_xlen_t x__len_ = Rf_xlength(x);
        
        const R_xlen_t out___len_ = 2;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(
          x__,
          out___,
          x__len_,
          quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        UNPROTECT(1);
        return out_;
      }

# a later index cannot change an earlier index or range

    Code
      fn
    Output
      function(x, i) {
          declare(type(x = double(3, 2)), type(i = integer(1)))
          next_row <- function() {
            i <<- i + 1L
            1L
          }
          c(x[i, next_row()], sum(x[i:3L, next_row()]))
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, i, out_) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(in) :: x(3, 2)
        integer(c_int), intent(in out) :: i
        real(c_double), intent(out) :: out_(2)
        ! manifest end
      
      
      
        block
          integer(c_int) :: btmp1_
          integer(c_int) :: btmp2_
          integer(c_int) :: btmp3_
          integer(c_int) :: btmp4_
          integer(c_int) :: btmp5_
      
          btmp2_ = i
          call next_row(btmp1_)
          btmp4_ = i
          btmp5_ = sign(1, 3_c_int-i)
          call next_row(btmp3_)
          out_ = [ x(btmp2_, btmp1_), sum(x(btmp4_:3_c_int:btmp5_, btmp3_)) ]
        end block
      
        contains
          subroutine next_row(res)
            use iso_c_binding, only: c_int
            implicit none
      
            integer(c_int), intent(out) :: res
      
            i = (i + 1_c_int)
            res = 1_c_int
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(
        const double* const x__,
        int* const i__,
        double* const out___);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != REALSXP) {
          Rf_error("typeof(x) must be 'double', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        const double* const x__ = REAL(x);
        const int* const x__dim_ = ({
        SEXP dim_ = Rf_getAttrib(x, R_DimSymbol);
        if (Rf_length(dim_) != 2) Rf_error(
          "x must be a 2D-array, but length(dim(x)) is %i",
          (int) Rf_length(dim_));
        INTEGER(dim_);});
        const int x__dim_1_ = x__dim_[0];
        const int x__dim_2_ = x__dim_[1];
        
        // i
        _args = CDR(_args);
        SEXP i = CAR(_args);
        if (TYPEOF(i) != INTSXP) {
          Rf_error("typeof(i) must be 'integer', not '%s'", Rf_type2char(TYPEOF(i)));
        }
        i = Rf_duplicate(i);
        SETCAR(_args, i);
        int* const i__ = INTEGER(i);
        const R_xlen_t i__len_ = Rf_xlength(i);
        
        if (x__dim_1_ != 3)
          Rf_error("dim(x)[1] must be 3, not %0.f",
                    (double)x__dim_1_);
        if (x__dim_2_ != 2)
          Rf_error("dim(x)[2] must be 2, not %0.f",
                    (double)x__dim_2_);
        if (i__len_ != 1)
          Rf_error("length(i) must be 1, not %0.f",
                    (double)i__len_);
        const R_xlen_t out___len_ = 2;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(x__, i__, out___);
        
        UNPROTECT(1);
        return out_;
      }

# range endpoints are evaluated once and in order

    Code
      fn
    Output
      function(x, i) {
          declare(type(x = double(3, 2)), type(i = integer(1)))
          last <- function() {
            i <<- 2L
            3L
          }
          sum(x[i:last(), 1L])
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, i, out_) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(in) :: x(3, 2)
        integer(c_int), intent(in out) :: i
        real(c_double), intent(out) :: out_
        ! manifest end
      
      
      
        block
          integer(c_int) :: btmp1_
          integer(c_int) :: btmp2_
      
          btmp2_ = i
          call last(btmp1_)
          out_ = sum(x(btmp2_:btmp1_:sign(1, btmp1_-btmp2_), 1_c_int))
        end block
      
        contains
          subroutine last(res)
            use iso_c_binding, only: c_int
            implicit none
      
            integer(c_int), intent(out) :: res
      
            i = 2_c_int
            res = 3_c_int
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(
        const double* const x__,
        int* const i__,
        double* const out___);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != REALSXP) {
          Rf_error("typeof(x) must be 'double', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        const double* const x__ = REAL(x);
        const int* const x__dim_ = ({
        SEXP dim_ = Rf_getAttrib(x, R_DimSymbol);
        if (Rf_length(dim_) != 2) Rf_error(
          "x must be a 2D-array, but length(dim(x)) is %i",
          (int) Rf_length(dim_));
        INTEGER(dim_);});
        const int x__dim_1_ = x__dim_[0];
        const int x__dim_2_ = x__dim_[1];
        
        // i
        _args = CDR(_args);
        SEXP i = CAR(_args);
        if (TYPEOF(i) != INTSXP) {
          Rf_error("typeof(i) must be 'integer', not '%s'", Rf_type2char(TYPEOF(i)));
        }
        i = Rf_duplicate(i);
        SETCAR(_args, i);
        int* const i__ = INTEGER(i);
        const R_xlen_t i__len_ = Rf_xlength(i);
        
        if (x__dim_1_ != 3)
          Rf_error("dim(x)[1] must be 3, not %0.f",
                    (double)x__dim_1_);
        if (x__dim_2_ != 2)
          Rf_error("dim(x)[2] must be 2, not %0.f",
                    (double)x__dim_2_);
        if (i__len_ != 1)
          Rf_error("length(i) must be 1, not %0.f",
                    (double)i__len_);
        const R_xlen_t out___len_ = (1);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(x__, i__, out___);
        
        UNPROTECT(1);
        return out_;
      }

# dropping a singleton range keeps the index read before a later call

    Code
      fn
    Output
      function(x, i) {
          declare(type(x = double(3, 2)), type(i = integer(1)))
          change <- function() {
            i <<- 2L
            1L
          }
          x[i:i, change()]
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, i, out_) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(in) :: x(3, 2)
        integer(c_int), intent(in out) :: i
        real(c_double), intent(out) :: out_
        ! manifest end
      
      
      
        block
          integer(c_int) :: btmp1_
          integer(c_int) :: btmp2_
      
          btmp2_ = i
          call change(btmp1_)
          out_ = x(btmp2_, btmp1_)
        end block
      
        contains
          subroutine change(res)
            use iso_c_binding, only: c_int
            implicit none
      
            integer(c_int), intent(out) :: res
      
            i = 2_c_int
            res = 1_c_int
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(
        const double* const x__,
        int* const i__,
        double* const out___);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != REALSXP) {
          Rf_error("typeof(x) must be 'double', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        const double* const x__ = REAL(x);
        const int* const x__dim_ = ({
        SEXP dim_ = Rf_getAttrib(x, R_DimSymbol);
        if (Rf_length(dim_) != 2) Rf_error(
          "x must be a 2D-array, but length(dim(x)) is %i",
          (int) Rf_length(dim_));
        INTEGER(dim_);});
        const int x__dim_1_ = x__dim_[0];
        const int x__dim_2_ = x__dim_[1];
        
        // i
        _args = CDR(_args);
        SEXP i = CAR(_args);
        if (TYPEOF(i) != INTSXP) {
          Rf_error("typeof(i) must be 'integer', not '%s'", Rf_type2char(TYPEOF(i)));
        }
        i = Rf_duplicate(i);
        SETCAR(_args, i);
        int* const i__ = INTEGER(i);
        const R_xlen_t i__len_ = Rf_xlength(i);
        
        if (x__dim_1_ != 3)
          Rf_error("dim(x)[1] must be 3, not %0.f",
                    (double)x__dim_1_);
        if (x__dim_2_ != 2)
          Rf_error("dim(x)[2] must be 2, not %0.f",
                    (double)x__dim_2_);
        if (i__len_ != 1)
          Rf_error("length(i) must be 1, not %0.f",
                    (double)i__len_);
        const R_xlen_t out___len_ = (1);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(x__, i__, out___);
        
        UNPROTECT(1);
        return out_;
      }

# replacement uses the original array and earlier indices

    Code
      fn
    Output
      function(x, i) {
          declare(type(x = double(2, 2)), type(i = integer(1)))
          change <- function() {
            i <<- 2L
            x[1L, 1L] <<- 8
            2L
          }
          x[i, change()] <- 7
          x
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, i) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(in out) :: x(2, 2)
        integer(c_int), intent(in out) :: i
        ! manifest end
      
      
      
        block
          integer(c_int) :: btmp1_
          real(c_double) :: btmp2_(2, 2)
          integer(c_int) :: btmp3_
          real(c_double) :: btmp4_
      
          btmp4_ = 7.0_c_double
          btmp2_ = x
          btmp3_ = i
          call change(btmp1_)
          btmp2_(btmp3_, btmp1_) = btmp4_
          x = btmp2_
        end block
      
        contains
          subroutine change(res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            integer(c_int), intent(out) :: res
      
            i = 2_c_int
            x(1_c_int, 1_c_int) = 8.0_c_double
            res = 2_c_int
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(double* const x__, int* const i__);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != REALSXP) {
          Rf_error("typeof(x) must be 'double', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        x = Rf_duplicate(x);
        SETCAR(_args, x);
        double* const x__ = REAL(x);
        const int* const x__dim_ = ({
        SEXP dim_ = Rf_getAttrib(x, R_DimSymbol);
        if (Rf_length(dim_) != 2) Rf_error(
          "x must be a 2D-array, but length(dim(x)) is %i",
          (int) Rf_length(dim_));
        INTEGER(dim_);});
        const int x__dim_1_ = x__dim_[0];
        const int x__dim_2_ = x__dim_[1];
        
        // i
        _args = CDR(_args);
        SEXP i = CAR(_args);
        if (TYPEOF(i) != INTSXP) {
          Rf_error("typeof(i) must be 'integer', not '%s'", Rf_type2char(TYPEOF(i)));
        }
        i = Rf_duplicate(i);
        SETCAR(_args, i);
        int* const i__ = INTEGER(i);
        const R_xlen_t i__len_ = Rf_xlength(i);
        
        if (x__dim_1_ != 2)
          Rf_error("dim(x)[1] must be 2, not %0.f",
                    (double)x__dim_1_);
        if (x__dim_2_ != 2)
          Rf_error("dim(x)[2] must be 2, not %0.f",
                    (double)x__dim_2_);
        if (i__len_ != 1)
          Rf_error("length(i) must be 1, not %0.f",
                    (double)i__len_);
        
        fn(x__, i__);
        
        return x;
      }

