# a reversed local sequence is evaluated once for the loop

    Code
      fn
    Output
      function(n) {
          declare(type(n = integer(1)))
          calls <- 0L
          seq_len <- function(z) {
            calls <<- calls + 1L
            c(4L, 5L, 6L)
          }
          a <- 0L
          for (i in rev((seq_len(n)))) {
            a <- 10L * a + i
          }
          list(a, calls)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(n, a, calls) bind(c)
        use iso_c_binding, only: c_int
        implicit none
      
        ! manifest start
        ! args
        integer(c_int), intent(in) :: n
        integer(c_int), intent(out) :: a
        integer(c_int), intent(out) :: calls
      
        ! locals
        integer(c_int) :: i
        integer(c_int) :: tmp1_
        ! manifest end
      
      
        calls = 0_c_int
      
        a = 0_c_int
        block
          integer(c_int) :: btmp1_(3)
      
          call seq_len(n, btmp1_)
          do tmp1_ = size(btmp1_), 1_c_int, -1_c_int
            i = btmp1_(tmp1_)
            a = ((10_c_int * a) + i)
          end do
        end block
      
        contains
          subroutine seq_len(z, res)
            use iso_c_binding, only: c_int
            implicit none
      
            integer(c_int), intent(in) :: z
            integer(c_int), intent(out) :: res(:)
      
            calls = (calls + 1_c_int)
            res = [ 4_c_int, 5_c_int, 6_c_int ]
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(
        const int* const n__,
        int* const a__,
        int* const calls__);
      
      SEXP fn_(SEXP _args) {
        // n
        _args = CDR(_args);
        SEXP n = CAR(_args);
        if (TYPEOF(n) != INTSXP) {
          Rf_error("typeof(n) must be 'integer', not '%s'", Rf_type2char(TYPEOF(n)));
        }
        const int* const n__ = INTEGER(n);
        const R_xlen_t n__len_ = Rf_xlength(n);
        
        if (n__len_ != 1)
          Rf_error("length(n) must be 1, not %0.f",
                    (double)n__len_);
        const R_xlen_t a__len_ = (1);
        SEXP a = PROTECT(Rf_allocVector(INTSXP, a__len_));
        int* a__ = INTEGER(a);
        const R_xlen_t calls__len_ = (1);
        SEXP calls = PROTECT(Rf_allocVector(INTSXP, calls__len_));
        int* calls__ = INTEGER(calls);
        
        fn(n__, a__, calls__);
        
        SEXP _ans = PROTECT(Rf_allocVector(VECSXP, 2));
        SET_VECTOR_ELT(_ans, 0, a);
        SET_VECTOR_ELT(_ans, 1, calls);
        UNPROTECT(3);
        return _ans;
      }

# forward loops and local rev use the returned values

    Code
      fn
    Output
      function(n) {
          declare(type(n = integer(1)))
          seq_len <- function(z) c(4L, 5L, 6L)
          a <- 0L
          for (i in seq_len(n)) {
            a <- 10L * a + i
          }
          a
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(n, a) bind(c)
        use iso_c_binding, only: c_int
        implicit none
      
        ! manifest start
        ! args
        integer(c_int), intent(in) :: n
        integer(c_int), intent(out) :: a
      
        ! locals
        integer(c_int) :: i
        integer(c_int) :: tmp1_
        ! manifest end
      
      
      
        a = 0_c_int
        block
          integer(c_int) :: btmp1_(3)
      
          call seq_len(n, btmp1_)
          do tmp1_ = 1_c_int, size(btmp1_)
            i = btmp1_(tmp1_)
            a = ((10_c_int * a) + i)
          end do
        end block
      
        contains
          subroutine seq_len(z, res)
            use iso_c_binding, only: c_int
            implicit none
      
            integer(c_int), intent(in) :: z
            integer(c_int), intent(out) :: res(:)
      
      
            res = [ 4_c_int, 5_c_int, 6_c_int ]
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(const int* const n__, int* const a__);
      
      SEXP fn_(SEXP _args) {
        // n
        _args = CDR(_args);
        SEXP n = CAR(_args);
        if (TYPEOF(n) != INTSXP) {
          Rf_error("typeof(n) must be 'integer', not '%s'", Rf_type2char(TYPEOF(n)));
        }
        const int* const n__ = INTEGER(n);
        const R_xlen_t n__len_ = Rf_xlength(n);
        
        if (n__len_ != 1)
          Rf_error("length(n) must be 1, not %0.f",
                    (double)n__len_);
        const R_xlen_t a__len_ = (1);
        SEXP a = PROTECT(Rf_allocVector(INTSXP, a__len_));
        int* a__ = INTEGER(a);
        
        fn(n__, a__);
        
        UNPROTECT(1);
        return a;
      }

