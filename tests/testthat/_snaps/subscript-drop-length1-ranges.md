# drop = FALSE keeps omitted axes when slicing a matrix

    Code
      fn
    Output
      function(x, lo, hi) {
          declare(
            type(x = double(NA, NA)),
            type(lo = integer(1)),
            type(hi = integer(1))
          )
          x[lo:hi, , drop = FALSE]
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, lo, hi, out_, x__dim_1_, x__dim_2_) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_int), intent(in), value :: x__dim_1_
        integer(c_int), intent(in), value :: x__dim_2_
      
        ! args
        real(c_double), intent(in) :: x(x__dim_1_, x__dim_2_)
        integer(c_int), intent(in) :: lo
        integer(c_int), intent(in) :: hi
        real(c_double), intent(out) :: out_((abs((hi - lo)) + 1), x__dim_2_)
        ! manifest end
      
      
        out_ = x(lo:hi:sign(1, hi-lo), :)
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(
        const double* const x__,
        const int* const lo__,
        const int* const hi__,
        double* const out___,
        const R_len_t x__dim_1_,
        const R_len_t x__dim_2_);
      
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
        
        // lo
        _args = CDR(_args);
        SEXP lo = CAR(_args);
        if (TYPEOF(lo) != INTSXP) {
          Rf_error("typeof(lo) must be 'integer', not '%s'", Rf_type2char(TYPEOF(lo)));
        }
        const int* const lo__ = INTEGER(lo);
        const R_xlen_t lo__len_ = Rf_xlength(lo);
        
        // hi
        _args = CDR(_args);
        SEXP hi = CAR(_args);
        if (TYPEOF(hi) != INTSXP) {
          Rf_error("typeof(hi) must be 'integer', not '%s'", Rf_type2char(TYPEOF(hi)));
        }
        const int* const hi__ = INTEGER(hi);
        const R_xlen_t hi__len_ = Rf_xlength(hi);
        
        if (lo__len_ != 1)
          Rf_error("length(lo) must be 1, not %0.f",
                    (double)lo__len_);
        if (hi__len_ != 1)
          Rf_error("length(hi) must be 1, not %0.f",
                    (double)hi__len_);
        const int _as_int_hi = Rf_asInteger(hi);
        const int _as_int_lo = Rf_asInteger(lo);
        const R_xlen_t out___len_ = (((((_as_int_hi - _as_int_lo)) < 0 ? -((_as_int_hi - _as_int_lo)) : ((_as_int_hi - _as_int_lo))) + 1)) * (x__dim_2_);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        {
          const SEXP _dim_sexp = PROTECT(Rf_allocVector(INTSXP, 2));
          int* const _dim = INTEGER(_dim_sexp);
          _dim[0] = ((((_as_int_hi - _as_int_lo)) < 0 ? -((_as_int_hi - _as_int_lo)) : ((_as_int_hi - _as_int_lo))) + 1);
          _dim[1] = x__dim_2_;
          Rf_dimgets(out_, _dim_sexp);
        }
        
        fn(
          x__,
          lo__,
          hi__,
          out___,
          x__dim_1_,
          x__dim_2_);
        
        UNPROTECT(2);
        return out_;
      }

# drop = FALSE keeps a row selected by a scalar argument

    Code
      fn
    Output
      function(x, i) {
          declare(type(x = double(NA, NA)), type(i = integer(1)))
          x[i, , drop = FALSE]
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, i, out_, x__dim_1_, x__dim_2_) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_int), intent(in), value :: x__dim_1_
        integer(c_int), intent(in), value :: x__dim_2_
      
        ! args
        real(c_double), intent(in) :: x(x__dim_1_, x__dim_2_)
        integer(c_int), intent(in) :: i
        real(c_double), intent(out) :: out_(1, x__dim_2_)
        ! manifest end
      
      
        out_ = x(i:i, :)
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(
        const double* const x__,
        const int* const i__,
        double* const out___,
        const R_len_t x__dim_1_,
        const R_len_t x__dim_2_);
      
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
        const int* const i__ = INTEGER(i);
        const R_xlen_t i__len_ = Rf_xlength(i);
        
        if (i__len_ != 1)
          Rf_error("length(i) must be 1, not %0.f",
                    (double)i__len_);
        const R_xlen_t out___len_ = (1) * (x__dim_2_);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        {
          const SEXP _dim_sexp = PROTECT(Rf_allocVector(INTSXP, 2));
          int* const _dim = INTEGER(_dim_sexp);
          _dim[0] = 1;
          _dim[1] = x__dim_2_;
          Rf_dimgets(out_, _dim_sexp);
        }
        
        fn(
          x__,
          i__,
          out___,
          x__dim_1_,
          x__dim_2_);
        
        UNPROTECT(2);
        return out_;
      }

# drop = FALSE leaves vector indexing unchanged

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(NA)), type(y = double(NA)))
          y <- x[2L, drop = FALSE]
          sum(y)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, out_, x__len_) bind(c)
        use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_ptrdiff_t), intent(in), value :: x__len_
      
        ! args
        real(c_double), intent(in) :: x(x__len_)
        real(c_double), intent(out) :: out_
      
        ! locals
        real(c_double), allocatable :: y(:)
        ! manifest end
      
      
        block
          real(c_double) :: btmp1_
      
          btmp1_ = x(2_c_int)
          if (allocated(y)) then
            if (size(y, 1, kind=c_ptrdiff_t) /= (1)) deallocate(y)
          end if
          if (.not. allocated(y)) allocate(y(1))
          y = btmp1_
        end block
        out_ = sum(y)
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(
        const double* const x__,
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
        
        const R_xlen_t out___len_ = (1);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(x__, out___, x__len_);
        
        UNPROTECT(1);
        return out_;
      }

# drop = TRUE drops only omitted axes known to be singletons

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(NA, 1)))
          x[,, drop = TRUE]
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, out_, x__dim_1_) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_int), intent(in), value :: x__dim_1_
      
        ! args
        real(c_double), intent(in) :: x(x__dim_1_, 1)
        real(c_double), intent(out) :: out_(x__dim_1_)
        ! manifest end
      
      
        out_ = x(:, 1_c_int)
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(
        const double* const x__,
        double* const out___,
        const R_len_t x__dim_1_);
      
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
        
        if (x__dim_2_ != 1)
          Rf_error("dim(x)[2] must be 1, not %0.f",
                    (double)x__dim_2_);
        const R_xlen_t out___len_ = x__dim_1_;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(x__, out___, x__dim_1_);
        
        UNPROTECT(1);
        return out_;
      }

# wrapped singleton ranges still drop their axes

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(NA, NA, NA)))
          x[rev(1:1), (2:2), , drop = TRUE]
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, out_, x__dim_1_, x__dim_2_, x__dim_3_) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_int), intent(in), value :: x__dim_1_
        integer(c_int), intent(in), value :: x__dim_2_
        integer(c_int), intent(in), value :: x__dim_3_
      
        ! args
        real(c_double), intent(in) :: x(x__dim_1_, x__dim_2_, x__dim_3_)
        real(c_double), intent(out) :: out_(x__dim_3_)
        ! manifest end
      
      
        out_ = x(1_c_int, 2_c_int, :)
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(
        const double* const x__,
        double* const out___,
        const R_len_t x__dim_1_,
        const R_len_t x__dim_2_,
        const R_len_t x__dim_3_);
      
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
        if (Rf_length(dim_) != 3) Rf_error(
          "x must be a 3D-array, but length(dim(x)) is %i",
          (int) Rf_length(dim_));
        INTEGER(dim_);});
        const int x__dim_1_ = x__dim_[0];
        const int x__dim_2_ = x__dim_[1];
        const int x__dim_3_ = x__dim_[2];
        
        const R_xlen_t out___len_ = x__dim_3_;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(
          x__,
          out___,
          x__dim_1_,
          x__dim_2_,
          x__dim_3_);
        
        UNPROTECT(1);
        return out_;
      }

# reassigned counts determine the number of selected rows

    Code
      fn
    Output
      function(x, change) {
          declare(type(x = double(NA, NA)), type(change = integer(1)))
          n <- 1L
          n <- n + change
          copies <- n
          c(sum(x[seq_len(n), ]), sum(x[rep.int(2L, copies), ]))
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, change, out_, x__dim_1_, x__dim_2_) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_int), intent(in), value :: x__dim_1_
        integer(c_int), intent(in), value :: x__dim_2_
      
        ! args
        real(c_double), intent(in) :: x(x__dim_1_, x__dim_2_)
        integer(c_int), intent(in) :: change
        real(c_double), intent(out) :: out_(2)
      
        ! locals
        integer(c_int) :: n
        integer(c_int) :: copies
        integer(c_int) :: tmp1_
        ! manifest end
      
      
        n = 1_c_int
        n = (n + change)
        copies = n
        out_ = [ sum(x(1:n, :)), sum(x([(2_c_int, tmp1_=1, int(copies, kind=c_int))], :)) ]
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(
        const double* const x__,
        const int* const change__,
        double* const out___,
        const R_len_t x__dim_1_,
        const R_len_t x__dim_2_);
      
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
        
        // change
        _args = CDR(_args);
        SEXP change = CAR(_args);
        if (TYPEOF(change) != INTSXP) {
          Rf_error("typeof(change) must be 'integer', not '%s'", Rf_type2char(TYPEOF(change)));
        }
        const int* const change__ = INTEGER(change);
        const R_xlen_t change__len_ = Rf_xlength(change);
        
        if (change__len_ != 1)
          Rf_error("length(change) must be 1, not %0.f",
                    (double)change__len_);
        const R_xlen_t out___len_ = 2;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(
          x__,
          change__,
          out___,
          x__dim_1_,
          x__dim_2_);
        
        UNPROTECT(1);
        return out_;
      }

# stored and reversed singleton sequences keep their rank on replacement

    Code
      fn
    Output
      function(x, row) {
          declare(type(x = double(3, 2)), type(row = double(1, 2)))
          idx <- 2L:2L
          x[idx, ] <- row
          x[rev(1:1), ] <- row
          x
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, row) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(in out) :: x(3, 2)
        real(c_double), intent(in) :: row(1, 2)
      
        ! locals
        integer(c_int), allocatable :: idx(:)
        ! manifest end
      
        allocate(idx((0 + 1)))
      
      
        idx = [2_c_int]
        x(idx, :) = row
        x([1_c_int], :) = row
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(double* const x__, const double* const row__);
      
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
        
        // row
        _args = CDR(_args);
        SEXP row = CAR(_args);
        if (TYPEOF(row) != REALSXP) {
          Rf_error("typeof(row) must be 'double', not '%s'", Rf_type2char(TYPEOF(row)));
        }
        const double* const row__ = REAL(row);
        const int* const row__dim_ = ({
        SEXP dim_ = Rf_getAttrib(row, R_DimSymbol);
        if (Rf_length(dim_) != 2) Rf_error(
          "row must be a 2D-array, but length(dim(row)) is %i",
          (int) Rf_length(dim_));
        INTEGER(dim_);});
        const int row__dim_1_ = row__dim_[0];
        const int row__dim_2_ = row__dim_[1];
        
        if (x__dim_1_ != 3)
          Rf_error("dim(x)[1] must be 3, not %0.f",
                    (double)x__dim_1_);
        if (x__dim_2_ != 2)
          Rf_error("dim(x)[2] must be 2, not %0.f",
                    (double)x__dim_2_);
        if (row__dim_1_ != 1)
          Rf_error("dim(row)[1] must be 1, not %0.f",
                    (double)row__dim_1_);
        if (row__dim_2_ != 2)
          Rf_error("dim(row)[2] must be 2, not %0.f",
                    (double)row__dim_2_);
        
        fn(x__, row__);
        
        return x;
      }

# separate calls in a range can select more than one row

    Code
      fn
    Output
      function(x, delta) {
          declare(type(x = double(NA, NA)), type(delta = integer(1)))
          calls <- 0L
          row_index <- function() {
            calls <<- calls + 1L
            2L + (calls - 1L) * delta
          }
          rows <- x[seq(row_index(), row_index(), by = 1L), ]
          sum(rows) + calls
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, delta, out_, x__dim_1_, x__dim_2_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_int, c_null_char
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_int), intent(in), value :: x__dim_1_
        integer(c_int), intent(in), value :: x__dim_2_
      
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        real(c_double), intent(in) :: x(x__dim_1_, x__dim_2_)
        integer(c_int), intent(in) :: delta
        real(c_double), intent(out) :: out_
      
        ! locals
        integer(c_int) :: calls
        real(c_double), allocatable :: rows(:, :)
        ! manifest end
      
      
        calls = 0_c_int
      
        block
          integer(c_int) :: btmp1_
          integer(c_int) :: btmp2_
      
          call row_index(btmp1_)
          call row_index(btmp2_)
      if (((btmp2_ /= btmp1_) .and. (sign(1_c_int, merge(int(1_c_int, kind=c_int), 1_c_int, btmp1_ /= btmp2_)) /= sign(1_c_int, btmp2_ -&
      & btmp1_)))) then
            call quickr_set_error_msg("wrong sign in 'by' argument in x[seq(a, b, by)]")
            return
          end if
          rows = x(btmp1_:btmp2_:merge(int(1_c_int, kind=c_int), 1_c_int, btmp1_ /= btmp2_), :)
        end block
        out_ = (sum(rows) + calls)
      
        contains
          subroutine row_index(res)
            use iso_c_binding, only: c_int
            implicit none
      
            integer(c_int), intent(out) :: res
      
            calls = (calls + 1_c_int)
            res = (2_c_int + (((calls - 1_c_int)) * delta))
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
        const double* const x__,
        const int* const delta__,
        double* const out___,
        const R_len_t x__dim_1_,
        const R_len_t x__dim_2_,
        char* quickr_err_msg);
      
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
        
        // delta
        _args = CDR(_args);
        SEXP delta = CAR(_args);
        if (TYPEOF(delta) != INTSXP) {
          Rf_error("typeof(delta) must be 'integer', not '%s'", Rf_type2char(TYPEOF(delta)));
        }
        const int* const delta__ = INTEGER(delta);
        const R_xlen_t delta__len_ = Rf_xlength(delta);
        
        if (delta__len_ != 1)
          Rf_error("length(delta) must be 1, not %0.f",
                    (double)delta__len_);
        const R_xlen_t out___len_ = (1);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(
          x__,
          delta__,
          out___,
          x__dim_1_,
          x__dim_2_,
          quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        UNPROTECT(1);
        return out_;
      }

