# <<- supports the same subset targets as [<- (e.g. x[1:2] <<- ...)

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(NA)))
          f <- function() {
            x[1:2] <<- 0
            NULL
          }
          f()
          x
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, x__len_) bind(c)
        use iso_c_binding, only: c_double, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_ptrdiff_t), intent(in), value :: x__len_
      
        ! args
        real(c_double), intent(in out) :: x(x__len_)
        ! manifest end
      
      
      
        call f()
      
        contains
          subroutine f()
            use iso_c_binding, only: c_double, c_int
            implicit none
      
      
      
            x(1_c_int:2_c_int:sign(1, 2_c_int-1_c_int)) = 0.0_c_double
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(double* const x__, const R_xlen_t x__len_);
      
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
        
        
        fn(x__, x__len_);
        
        return x;
      }

