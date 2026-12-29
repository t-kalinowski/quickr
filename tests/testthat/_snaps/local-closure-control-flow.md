# assigning a call result shadows the closure formal it reads

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(1)))
          inc <- function(n) n + 1
          wrap <- function(v) {
            v <- inc(v)
            v
          }
          wrap(x)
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
        real(c_double), intent(in) :: x
        real(c_double), intent(out) :: out_
        ! manifest end
      
      
      
      
        call wrap(x, out_)
      
        contains
          subroutine inc(n, res)
            use iso_c_binding, only: c_double
            implicit none
      
            real(c_double), intent(in) :: n
            real(c_double), intent(out) :: res
      
      
            res = (n + 1.0_c_double)
          end subroutine
          subroutine wrap(v, res)
            use iso_c_binding, only: c_double
            implicit none
      
            real(c_double), intent(in) :: v
            real(c_double), intent(out) :: res
            real(c_double) :: v__local_
      
            call inc(v, v__local_)
      
            res = v__local_
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(const double* const x__, double* const out___);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != REALSXP) {
          Rf_error("typeof(x) must be 'double', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        const double* const x__ = REAL(x);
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

# sapply can bind a local result over a closure formal

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(3)))
          wrap <- function(values) {
            values <- sapply(values, function(v) v + 1)
            values
          }
          wrap(x)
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
        real(c_double), intent(in) :: x(3)
        real(c_double), intent(out) :: out_(3)
        ! manifest end
      
      
      
        call wrap(x, out_)
      
        contains
          subroutine closure1_(v, res)
            use iso_c_binding, only: c_double
            implicit none
      
            real(c_double), intent(in) :: v
            real(c_double), intent(out) :: res
      
      
            res = (v + 1.0_c_double)
          end subroutine
          subroutine wrap(values, res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(in) :: values(:)
            real(c_double), intent(out) :: res(:)
            integer(c_int) :: ctmp1_
            real(c_double) :: values__local_(3)
      
            do ctmp1_ = 1_c_int, size(values)
              call closure1_(values(ctmp1_), values__local_(ctmp1_))
      
            end do
      
      
            res = values__local_
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(const double* const x__, double* const out___);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != REALSXP) {
          Rf_error("typeof(x) must be 'double', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        const double* const x__ = REAL(x);
        const R_xlen_t x__len_ = Rf_xlength(x);
        
        if (x__len_ != 3)
          Rf_error("length(x) must be 3, not %0.f",
                    (double)x__len_);
        const R_xlen_t out___len_ = 3;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(x__, out___);
        
        UNPROTECT(1);
        return out_;
      }

# local closures support NULL defaults via optional args

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(1)))
          f <- function(a = NULL) {
            if (is.null(a)) {
              a <- x + 1
            }
            a * 2
          }
          f()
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
        real(c_double), intent(in) :: x
        real(c_double), intent(out) :: out_
        ! manifest end
      
      
      
        call f(res = out_)
      
        contains
          subroutine f(a, res)
            use iso_c_binding, only: c_double
            implicit none
      
            real(c_double), intent(in), optional :: a
            real(c_double), intent(out) :: res
            real(c_double) :: a__local_
      
            if (present(a)) then
              a__local_ = a
            end if
            if ((.not. present(a))) then
              a__local_ = (x + 1.0_c_double)
            end if
            res = (a__local_ * 2.0_c_double)
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(const double* const x__, double* const out___);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != REALSXP) {
          Rf_error("typeof(x) must be 'double', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        const double* const x__ = REAL(x);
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

