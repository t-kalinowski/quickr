# rep.int reads the index before evaluating the count

    Code
      fn
    Output
      function(x, i) {
          declare(type(x = double(n)), type(i = integer(1)))
          change <- function() {
            i <<- 2L
            2L
          }
          sum(x[rep.int(i, change())])
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, i, out_, x__len_) bind(c)
        use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_ptrdiff_t), intent(in), value :: x__len_
      
        ! args
        real(c_double), intent(in) :: x(x__len_)
        integer(c_int), intent(in out) :: i
        real(c_double), intent(out) :: out_
      
        ! locals
        integer(c_int) :: tmp1_
        ! manifest end
      
      
      
        block
          integer(c_int) :: btmp1_
          integer(c_int) :: btmp2_
      
          btmp2_ = i
          call change(btmp1_)
          out_ = sum(x([(btmp2_, tmp1_=1, int(btmp1_, kind=c_int))]))
        end block
      
        contains
          subroutine change(res)
            use iso_c_binding, only: c_int
            implicit none
      
            integer(c_int), intent(out) :: res
      
            i = 2_c_int
            res = 2_c_int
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
        
        if (i__len_ != 1)
          Rf_error("length(i) must be 1, not %0.f",
                    (double)i__len_);
        const R_xlen_t out___len_ = (1);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(
          x__,
          i__,
          out___,
          x__len_);
        
        UNPROTECT(1);
        return out_;
      }

# grouping preserves index syntax on reads and replacements

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(4)))
          x[(1L:2L)] <- x[(rep.int(3L, 2L))]
          x
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(in out) :: x(4)
      
        ! locals
        integer(c_int) :: tmp1_
        ! manifest end
      
      
        x(1_c_int:2_c_int:sign(1, 2_c_int-1_c_int)) = x(([(3_c_int, tmp1_=1, int(2_c_int, kind=c_int))]))
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(double* const x__);
      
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
        
        if (x__len_ != 4)
          Rf_error("length(x) must be 4, not %0.f",
                    (double)x__len_);
        
        fn(x__);
        
        return x;
      }

