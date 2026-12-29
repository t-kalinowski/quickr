# matrix multiplication resolves a local t before selecting a transpose

    Code
      fn
    Output
      function(x, b) {
          declare(type(x = double(2, 2)), type(b = double(2)))
          t <- function(a) a
          t(x) %*% b
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, b, out_) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(in) :: x(2, 2)
        real(c_double), intent(in) :: b(2)
        real(c_double), intent(out) :: out_(2, 1)
        ! manifest end
      
      
      
        block
          real(c_double) :: btmp1_(2, 2)
      
          call t(x, btmp1_)
      call dgemv('N', int(2, kind=c_int), int(2, kind=c_int), 1.0_c_double, btmp1_, int(2, kind=c_int), b, 1_c_int, 0.0_c_double, out_,&
      & 1_c_int)
        end block
      
        contains
          subroutine t(a, res)
            use iso_c_binding, only: c_double
            implicit none
      
            real(c_double), intent(in) :: a(:, :)
            real(c_double), intent(out) :: res(:, :)
      
      
            res = a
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
        const double* const b__,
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
        
        // b
        _args = CDR(_args);
        SEXP b = CAR(_args);
        if (TYPEOF(b) != REALSXP) {
          Rf_error("typeof(b) must be 'double', not '%s'", Rf_type2char(TYPEOF(b)));
        }
        const double* const b__ = REAL(b);
        const R_xlen_t b__len_ = Rf_xlength(b);
        
        if (x__dim_1_ != 2)
          Rf_error("dim(x)[1] must be 2, not %0.f",
                    (double)x__dim_1_);
        if (x__dim_2_ != 2)
          Rf_error("dim(x)[2] must be 2, not %0.f",
                    (double)x__dim_2_);
        if (b__len_ != 2)
          Rf_error("length(b) must be 2, not %0.f",
                    (double)b__len_);
        const R_xlen_t out___len_ = (2) * (1);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        {
          const SEXP _dim_sexp = PROTECT(Rf_allocVector(INTSXP, 2));
          int* const _dim = INTEGER(_dim_sexp);
          _dim[0] = 2;
          _dim[1] = 1;
          Rf_dimgets(out_, _dim_sexp);
        }
        
        fn(x__, b__, out___);
        
        UNPROTECT(2);
        return out_;
      }

