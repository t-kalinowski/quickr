# array() recognizes parenthesized fill expressions

    Code
      fn
    Output
      function() {
          sum(array((numeric(2)), dim = 4))
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(out_) bind(c)
        use iso_c_binding, only: c_double
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(out) :: out_
        ! manifest end
      
        block
          real(c_double) :: btmp1_(4)
      
          btmp1_ = (0.0_c_double)
          out_ = sum(btmp1_)
        end block
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(double* const out___);
      
      SEXP fn_(SEXP _args) {
        
        const R_xlen_t out___len_ = (1);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(out___);
        
        UNPROTECT(1);
        return out_;
      }

