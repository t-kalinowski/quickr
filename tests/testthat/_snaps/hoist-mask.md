# hoist mask

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(NA)))
          out <- max(x)
          out
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, out, x__len_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_null_char, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_ptrdiff_t), intent(in), value :: x__len_
      
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        real(c_double), intent(in) :: x(x__len_)
        real(c_double), intent(out) :: out
        ! manifest end
      
      
        if (size(x, kind=c_ptrdiff_t) == 0_c_ptrdiff_t) then
          call quickr_set_error_msg("min()/max() of empty inputs are not supported")
          return
        end if
        out = maxval(x)
      
        contains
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
        const double* const x__,
        double* const out__,
        const R_xlen_t x__len_,
        char* quickr_err_msg);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != REALSXP) {
          Rf_error("typeof(x) must be 'double', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        const double* const x__ = REAL(x);
        const R_xlen_t x__len_ = Rf_xlength(x);
        
        const R_xlen_t out__len_ = (1);
        SEXP out = PROTECT(Rf_allocVector(REALSXP, out__len_));
        double* out__ = REAL(out);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(
          x__,
          out__,
          x__len_,
          quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        UNPROTECT(1);
        return out;
      }

---

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(NA)))
          out <- max(x[x >= 0])
          out
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, out, x__len_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_int, c_null_char, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_ptrdiff_t), intent(in), value :: x__len_
      
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        real(c_double), intent(in) :: x(x__len_)
        real(c_double), intent(out) :: out
        ! manifest end
      
      
        if (.not. (any((x >= 0_c_int)))) then
          call quickr_set_error_msg("min()/max() of empty inputs are not supported")
          return
        end if
        out = maxval(x, mask = (x >= 0_c_int))
      
        contains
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
        const double* const x__,
        double* const out__,
        const R_xlen_t x__len_,
        char* quickr_err_msg);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != REALSXP) {
          Rf_error("typeof(x) must be 'double', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        const double* const x__ = REAL(x);
        const R_xlen_t x__len_ = Rf_xlength(x);
        
        const R_xlen_t out__len_ = (1);
        SEXP out = PROTECT(Rf_allocVector(REALSXP, out__len_));
        double* out__ = REAL(out);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(
          x__,
          out__,
          x__len_,
          quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        UNPROTECT(1);
        return out;
      }

# a reversal consumes a subset before changing the order

    Code
      fn
    Output
      function(x, keep) {
          declare(type(x = double(n)), type(keep = logical(n)))
          sum(rev(x[keep]))
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, keep, out_, x__len_) bind(c)
        use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_ptrdiff_t), intent(in), value :: x__len_
      
        ! args
        real(c_double), intent(in) :: x(x__len_)
        integer(c_int), intent(in) :: keep(x__len_) ! logical
        real(c_double), intent(out) :: out_
        ! manifest end
      
      
        block
          real(c_double), allocatable :: btmp1_(:)
      
          btmp1_ = pack(x, (keep/=0))
          out_ = sum(btmp1_(size(btmp1_):1:-1))
        end block
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(
        const double* const x__,
        const int* const keep__,
        double* const out___,
        const R_xlen_t x__len_);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != REALSXP) {
          Rf_error("typeof(x) must be 'double', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        const double* const x__ = REAL(x);
        const R_xlen_t x__len_ = Rf_xlength(x);
        
        // keep
        _args = CDR(_args);
        SEXP keep = CAR(_args);
        if (TYPEOF(keep) != LGLSXP) {
          Rf_error("typeof(keep) must be 'logical', not '%s'", Rf_type2char(TYPEOF(keep)));
        }
        const int* const keep__ = LOGICAL(keep);
        const R_xlen_t keep__len_ = Rf_xlength(keep);
        
        if (x__len_ != keep__len_)
          Rf_error("length(keep) must equal length(x),"
                   " but are %0.f and %0.f",
                    (double)keep__len_, (double)x__len_);
        const R_xlen_t out___len_ = (1);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(
          x__,
          keep__,
          out___,
          x__len_);
        
        UNPROTECT(1);
        return out_;
      }

# a later operand cannot change a selection already made

    Code
      fn
    Output
      function(x, keep) {
          declare(type(x = double(n)), type(keep = logical(n)))
          change <- function() {
            keep[1L] <<- FALSE
            1
          }
          sum(x[keep] + change())
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, keep, out_, x__len_) bind(c)
        use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_ptrdiff_t), intent(in), value :: x__len_
      
        ! args
        real(c_double), intent(in) :: x(x__len_)
        integer(c_int), intent(in out) :: keep(x__len_) ! logical
        real(c_double), intent(out) :: out_
        ! manifest end
      
      
      
        block
          real(c_double) :: btmp1_
          real(c_double), allocatable :: btmp2_(:)
      
          btmp2_ = pack(x, (keep/=0))
          call change(btmp1_)
          out_ = sum((btmp2_ + btmp1_))
        end block
      
        contains
          subroutine change(res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(out) :: res
      
            keep(1_c_int) = .false.
            res = 1.0_c_double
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
        int* const keep__,
        double* const out___,
        const R_xlen_t x__len_);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != REALSXP) {
          Rf_error("typeof(x) must be 'double', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        const double* const x__ = REAL(x);
        const R_xlen_t x__len_ = Rf_xlength(x);
        
        // keep
        _args = CDR(_args);
        SEXP keep = CAR(_args);
        if (TYPEOF(keep) != LGLSXP) {
          Rf_error("typeof(keep) must be 'logical', not '%s'", Rf_type2char(TYPEOF(keep)));
        }
        keep = Rf_duplicate(keep);
        SETCAR(_args, keep);
        int* const keep__ = LOGICAL(keep);
        const R_xlen_t keep__len_ = Rf_xlength(keep);
        
        if (x__len_ != keep__len_)
          Rf_error("length(keep) must equal length(x),"
                   " but are %0.f and %0.f",
                    (double)keep__len_, (double)x__len_);
        const R_xlen_t out___len_ = (1);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(
          x__,
          keep__,
          out___,
          x__len_);
        
        UNPROTECT(1);
        return out_;
      }

# equal selections can share a reduction mask

    Code
      fn
    Output
      function(x, keep) {
          declare(type(x = double(n)), type(keep = logical(n)))
          sum((x[keep] + x[keep]) * 2)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, keep, out_, x__len_) bind(c)
        use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_ptrdiff_t), intent(in), value :: x__len_
      
        ! args
        real(c_double), intent(in) :: x(x__len_)
        integer(c_int), intent(in) :: keep(x__len_) ! logical
        real(c_double), intent(out) :: out_
        ! manifest end
      
      
        out_ = sum((((x + x)) * 2.0_c_double), mask = (keep/=0))
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(
        const double* const x__,
        const int* const keep__,
        double* const out___,
        const R_xlen_t x__len_);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != REALSXP) {
          Rf_error("typeof(x) must be 'double', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        const double* const x__ = REAL(x);
        const R_xlen_t x__len_ = Rf_xlength(x);
        
        // keep
        _args = CDR(_args);
        SEXP keep = CAR(_args);
        if (TYPEOF(keep) != LGLSXP) {
          Rf_error("typeof(keep) must be 'logical', not '%s'", Rf_type2char(TYPEOF(keep)));
        }
        const int* const keep__ = LOGICAL(keep);
        const R_xlen_t keep__len_ = Rf_xlength(keep);
        
        if (x__len_ != keep__len_)
          Rf_error("length(keep) must equal length(x),"
                   " but are %0.f and %0.f",
                    (double)keep__len_, (double)x__len_);
        const R_xlen_t out___len_ = (1);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(
          x__,
          keep__,
          out___,
          x__len_);
        
        UNPROTECT(1);
        return out_;
      }

# another vector must match the selected length

    Code
      fn
    Output
      function(x, keep, y) {
          declare(type(x = double(n)), type(keep = logical(n)), type(y = double(k)))
          sum(x[keep] + y)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, keep, y, out_, x__len_, y__len_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_int, c_null_char, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_ptrdiff_t), intent(in), value :: x__len_
        integer(c_ptrdiff_t), intent(in), value :: y__len_
      
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        real(c_double), intent(in) :: x(x__len_)
        integer(c_int), intent(in) :: keep(x__len_) ! logical
        real(c_double), intent(in) :: y(y__len_)
        real(c_double), intent(out) :: out_
        ! manifest end
      
      
        block
          real(c_double), allocatable :: btmp1_(:)
      
          btmp1_ = pack(x, (keep/=0))
          if (size(btmp1_, kind=c_ptrdiff_t) /= size(y, kind=c_ptrdiff_t)) then
      call quickr_set_error_msg("elementwise vector operations require equal lengths or a scalar operand; R-style recycling is not&
      & supported")
            return
          end if
          out_ = sum((btmp1_ + y))
        end block
      
        contains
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
        const double* const x__,
        const int* const keep__,
        const double* const y__,
        double* const out___,
        const R_xlen_t x__len_,
        const R_xlen_t y__len_,
        char* quickr_err_msg);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != REALSXP) {
          Rf_error("typeof(x) must be 'double', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        const double* const x__ = REAL(x);
        const R_xlen_t x__len_ = Rf_xlength(x);
        
        // keep
        _args = CDR(_args);
        SEXP keep = CAR(_args);
        if (TYPEOF(keep) != LGLSXP) {
          Rf_error("typeof(keep) must be 'logical', not '%s'", Rf_type2char(TYPEOF(keep)));
        }
        const int* const keep__ = LOGICAL(keep);
        const R_xlen_t keep__len_ = Rf_xlength(keep);
        
        // y
        _args = CDR(_args);
        SEXP y = CAR(_args);
        if (TYPEOF(y) != REALSXP) {
          Rf_error("typeof(y) must be 'double', not '%s'", Rf_type2char(TYPEOF(y)));
        }
        const double* const y__ = REAL(y);
        const R_xlen_t y__len_ = Rf_xlength(y);
        
        if (x__len_ != keep__len_)
          Rf_error("length(keep) must equal length(x),"
                   " but are %0.f and %0.f",
                    (double)keep__len_, (double)x__len_);
        const R_xlen_t out___len_ = (1);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(
          x__,
          keep__,
          y__,
          out___,
          x__len_,
          y__len_,
          quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        UNPROTECT(1);
        return out_;
      }

# a matrix uses the selected values once per column

    Code
      fn
    Output
      function(x, keep, y) {
          declare(
            type(x = double(n)),
            type(keep = logical(n)),
            type(y = double(2, 2))
          )
          sum(y - x[keep])
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, keep, y, out_, x__len_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_int, c_null_char, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_ptrdiff_t), intent(in), value :: x__len_
      
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        real(c_double), intent(in) :: x(x__len_)
        integer(c_int), intent(in) :: keep(x__len_) ! logical
        real(c_double), intent(in) :: y(2, 2)
        real(c_double), intent(out) :: out_
        ! manifest end
      
      
        block
          real(c_double), allocatable :: btmp1_(:)
      
          btmp1_ = pack(x, (keep/=0))
          if (size(btmp1_, kind=c_ptrdiff_t) /= 2) then
      call quickr_set_error_msg("elementwise vector-matrix operations require a scalar or a vector length equal to the matrix first&
      & dimension (nrow)")
            return
          end if
          out_ = sum((y - reshape(btmp1_, [int(2), int(2)], pad = btmp1_)))
        end block
      
        contains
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
        const double* const x__,
        const int* const keep__,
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
        const double* const x__ = REAL(x);
        const R_xlen_t x__len_ = Rf_xlength(x);
        
        // keep
        _args = CDR(_args);
        SEXP keep = CAR(_args);
        if (TYPEOF(keep) != LGLSXP) {
          Rf_error("typeof(keep) must be 'logical', not '%s'", Rf_type2char(TYPEOF(keep)));
        }
        const int* const keep__ = LOGICAL(keep);
        const R_xlen_t keep__len_ = Rf_xlength(keep);
        
        // y
        _args = CDR(_args);
        SEXP y = CAR(_args);
        if (TYPEOF(y) != REALSXP) {
          Rf_error("typeof(y) must be 'double', not '%s'", Rf_type2char(TYPEOF(y)));
        }
        const double* const y__ = REAL(y);
        const int* const y__dim_ = ({
        SEXP dim_ = Rf_getAttrib(y, R_DimSymbol);
        if (Rf_length(dim_) != 2) Rf_error(
          "y must be a 2D-array, but length(dim(y)) is %i",
          (int) Rf_length(dim_));
        INTEGER(dim_);});
        const int y__dim_1_ = y__dim_[0];
        const int y__dim_2_ = y__dim_[1];
        
        if (x__len_ != keep__len_)
          Rf_error("length(keep) must equal length(x),"
                   " but are %0.f and %0.f",
                    (double)keep__len_, (double)x__len_);
        if (y__dim_1_ != 2)
          Rf_error("dim(y)[1] must be 2, not %0.f",
                    (double)y__dim_1_);
        if (y__dim_2_ != 2)
          Rf_error("dim(y)[2] must be 2, not %0.f",
                    (double)y__dim_2_);
        const R_xlen_t out___len_ = (1);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(
          x__,
          keep__,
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

