# runif generates random numbers

    Code
      fn
    Output
      function(n) {
          declare(type(n = integer(1)))
          runif(n)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(n, out_) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! args
        integer(c_int), intent(in) :: n
        real(c_double), intent(out) :: out_(n)
      
        ! locals
        integer(c_int) :: tmp1_
        ! manifest end
      
        interface
          function unif_rand() bind(c, name = "unif_rand") result(u)
            use iso_c_binding, only: c_double
            real(c_double) :: u
          end function unif_rand
        end interface
      
      
        out_ = [(unif_rand(), tmp1_=1, n)]
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      #include <R_ext/Random.h>
      
      
      extern void fn(const int* const n__, double* const out___);
      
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
        const int _as_int_n = Rf_asInteger(n);
        const R_xlen_t out___len_ = _as_int_n;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        GetRNGstate();
        fn(n__, out___);
        PutRNGstate();
        
        UNPROTECT(1);
        return out_;
      }

---

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(NA)))
          x * runif(1)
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
        real(c_double), intent(in) :: x(x__len_)
        real(c_double), intent(out) :: out_(x__len_)
        ! manifest end
      
        interface
          function unif_rand() bind(c, name = "unif_rand") result(u)
            use iso_c_binding, only: c_double
            real(c_double) :: u
          end function unif_rand
        end interface
      
      
        block
          real(c_double) :: btmp1_
      
          btmp1_ = unif_rand()
          out_ = (x * btmp1_)
        end block
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      #include <R_ext/Random.h>
      
      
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
        
        const R_xlen_t out___len_ = x__len_;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        GetRNGstate();
        fn(x__, out___, x__len_);
        PutRNGstate();
        
        UNPROTECT(1);
        return out_;
      }

---

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(NA)))
          x * runif(length(x))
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
        real(c_double), intent(in) :: x(x__len_)
        real(c_double), intent(out) :: out_(x__len_)
      
        ! locals
        integer(c_int) :: tmp1_
        ! manifest end
      
        interface
          function unif_rand() bind(c, name = "unif_rand") result(u)
            use iso_c_binding, only: c_double
            real(c_double) :: u
          end function unif_rand
        end interface
      
      
        block
          real(c_double), allocatable :: btmp1_(:)
      
          allocate(btmp1_(x__len_))
          btmp1_ = [(unif_rand(), tmp1_=1, x__len_)]
          if (size(x, kind=c_ptrdiff_t) /= size(btmp1_, kind=c_ptrdiff_t)) then
      call quickr_set_error_msg("elementwise vector operations require equal lengths or a scalar operand; R-style recycling is not&
      & supported")
            return
          end if
          out_ = (x * btmp1_)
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
      #include <R_ext/Random.h>
      
      
      extern void fn(
        const double* const x__,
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
        
        const R_xlen_t out___len_ = x__len_;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        GetRNGstate();
        fn(
          x__,
          out___,
          x__len_,
          quickr_err_msg);
        PutRNGstate();
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        UNPROTECT(1);
        return out_;
      }

# runif with min/max

    Code
      fn
    Output
      function(n, a, b) {
          declare(
            type(n = integer(1)),
            type(a = double(1)),
            type(b = double(1))
          )
          runif(n, a, b)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(n, a, b, out_) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! args
        integer(c_int), intent(in) :: n
        real(c_double), intent(in) :: a
        real(c_double), intent(in) :: b
        real(c_double), intent(out) :: out_(n)
      
        ! locals
        integer(c_int) :: tmp1_
        ! manifest end
      
        interface
          function unif_rand() bind(c, name = "unif_rand") result(u)
            use iso_c_binding, only: c_double
            real(c_double) :: u
          end function unif_rand
        end interface
      
      
        out_ = [((a + (unif_rand() * (b - a))), tmp1_=1, n)]
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      #include <R_ext/Random.h>
      
      
      extern void fn(
        const int* const n__,
        const double* const a__,
        const double* const b__,
        double* const out___);
      
      SEXP fn_(SEXP _args) {
        // n
        _args = CDR(_args);
        SEXP n = CAR(_args);
        if (TYPEOF(n) != INTSXP) {
          Rf_error("typeof(n) must be 'integer', not '%s'", Rf_type2char(TYPEOF(n)));
        }
        const int* const n__ = INTEGER(n);
        const R_xlen_t n__len_ = Rf_xlength(n);
        
        // a
        _args = CDR(_args);
        SEXP a = CAR(_args);
        if (TYPEOF(a) != REALSXP) {
          Rf_error("typeof(a) must be 'double', not '%s'", Rf_type2char(TYPEOF(a)));
        }
        const double* const a__ = REAL(a);
        const R_xlen_t a__len_ = Rf_xlength(a);
        
        // b
        _args = CDR(_args);
        SEXP b = CAR(_args);
        if (TYPEOF(b) != REALSXP) {
          Rf_error("typeof(b) must be 'double', not '%s'", Rf_type2char(TYPEOF(b)));
        }
        const double* const b__ = REAL(b);
        const R_xlen_t b__len_ = Rf_xlength(b);
        
        if (n__len_ != 1)
          Rf_error("length(n) must be 1, not %0.f",
                    (double)n__len_);
        if (a__len_ != 1)
          Rf_error("length(a) must be 1, not %0.f",
                    (double)a__len_);
        if (b__len_ != 1)
          Rf_error("length(b) must be 1, not %0.f",
                    (double)b__len_);
        const int _as_int_n = Rf_asInteger(n);
        const R_xlen_t out___len_ = _as_int_n;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        GetRNGstate();
        fn(
          n__,
          a__,
          b__,
          out___);
        PutRNGstate();
        
        UNPROTECT(1);
        return out_;
      }

---

    Code
      fn
    Output
      function(n, b) {
          declare(
            type(n = integer(1)),
            type(b = double(1))
          )
          runif(n, max = b)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(n, b, out_) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! args
        integer(c_int), intent(in) :: n
        real(c_double), intent(in) :: b
        real(c_double), intent(out) :: out_(n)
      
        ! locals
        integer(c_int) :: tmp1_
        ! manifest end
      
        interface
          function unif_rand() bind(c, name = "unif_rand") result(u)
            use iso_c_binding, only: c_double
            real(c_double) :: u
          end function unif_rand
        end interface
      
      
        out_ = [(unif_rand() * b, tmp1_=1, n)]
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      #include <R_ext/Random.h>
      
      
      extern void fn(
        const int* const n__,
        const double* const b__,
        double* const out___);
      
      SEXP fn_(SEXP _args) {
        // n
        _args = CDR(_args);
        SEXP n = CAR(_args);
        if (TYPEOF(n) != INTSXP) {
          Rf_error("typeof(n) must be 'integer', not '%s'", Rf_type2char(TYPEOF(n)));
        }
        const int* const n__ = INTEGER(n);
        const R_xlen_t n__len_ = Rf_xlength(n);
        
        // b
        _args = CDR(_args);
        SEXP b = CAR(_args);
        if (TYPEOF(b) != REALSXP) {
          Rf_error("typeof(b) must be 'double', not '%s'", Rf_type2char(TYPEOF(b)));
        }
        const double* const b__ = REAL(b);
        const R_xlen_t b__len_ = Rf_xlength(b);
        
        if (n__len_ != 1)
          Rf_error("length(n) must be 1, not %0.f",
                    (double)n__len_);
        if (b__len_ != 1)
          Rf_error("length(b) must be 1, not %0.f",
                    (double)b__len_);
        const int _as_int_n = Rf_asInteger(n);
        const R_xlen_t out___len_ = _as_int_n;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        GetRNGstate();
        fn(n__, b__, out___);
        PutRNGstate();
        
        UNPROTECT(1);
        return out_;
      }

---

    Code
      fn
    Output
      function(b) {
          declare(
            type(b = double(1))
          )
          runif(1, max = b)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(b, out_) bind(c)
        use iso_c_binding, only: c_double
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(in) :: b
        real(c_double), intent(out) :: out_
        ! manifest end
      
        interface
          function unif_rand() bind(c, name = "unif_rand") result(u)
            use iso_c_binding, only: c_double
            real(c_double) :: u
          end function unif_rand
        end interface
      
      
        out_ = unif_rand() * b
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      #include <R_ext/Random.h>
      
      
      extern void fn(const double* const b__, double* const out___);
      
      SEXP fn_(SEXP _args) {
        // b
        _args = CDR(_args);
        SEXP b = CAR(_args);
        if (TYPEOF(b) != REALSXP) {
          Rf_error("typeof(b) must be 'double', not '%s'", Rf_type2char(TYPEOF(b)));
        }
        const double* const b__ = REAL(b);
        const R_xlen_t b__len_ = Rf_xlength(b);
        
        if (b__len_ != 1)
          Rf_error("length(b) must be 1, not %0.f",
                    (double)b__len_);
        const R_xlen_t out___len_ = (1);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        GetRNGstate();
        fn(b__, out___);
        PutRNGstate();
        
        UNPROTECT(1);
        return out_;
      }

---

    Code
      fn
    Output
      function(b) {
          declare(
            type(b = double(1))
          )
          runif(10, max = b)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(b, out_) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(in) :: b
        real(c_double), intent(out) :: out_(10)
      
        ! locals
        integer(c_int) :: tmp1_
        ! manifest end
      
        interface
          function unif_rand() bind(c, name = "unif_rand") result(u)
            use iso_c_binding, only: c_double
            real(c_double) :: u
          end function unif_rand
        end interface
      
      
        out_ = [(unif_rand() * b, tmp1_=1, 10)]
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      #include <R_ext/Random.h>
      
      
      extern void fn(const double* const b__, double* const out___);
      
      SEXP fn_(SEXP _args) {
        // b
        _args = CDR(_args);
        SEXP b = CAR(_args);
        if (TYPEOF(b) != REALSXP) {
          Rf_error("typeof(b) must be 'double', not '%s'", Rf_type2char(TYPEOF(b)));
        }
        const double* const b__ = REAL(b);
        const R_xlen_t b__len_ = Rf_xlength(b);
        
        if (b__len_ != 1)
          Rf_error("length(b) must be 1, not %0.f",
                    (double)b__len_);
        const R_xlen_t out___len_ = 10;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        GetRNGstate();
        fn(b__, out___);
        PutRNGstate();
        
        UNPROTECT(1);
        return out_;
      }

# impure runif() bounds are evaluated exactly once

    Code
      fn
    Output
      function() {
          out <- runif(2L, runif(1L), 10)
          out
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(out) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(out) :: out(2)
      
        ! locals
        integer(c_int) :: tmp1_
        ! manifest end
      
        interface
          function unif_rand() bind(c, name = "unif_rand") result(u)
            use iso_c_binding, only: c_double
            real(c_double) :: u
          end function unif_rand
        end interface
      
        block
          real(c_double) :: btmp1_
      
          btmp1_ = unif_rand()
          out = [((btmp1_ + (unif_rand() * (10.0_c_double - btmp1_))), tmp1_=1, 2)]
        end block
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      #include <R_ext/Random.h>
      
      
      extern void fn(double* const out__);
      
      SEXP fn_(SEXP _args) {
        
        const R_xlen_t out__len_ = 2;
        SEXP out = PROTECT(Rf_allocVector(REALSXP, out__len_));
        double* out__ = REAL(out);
        
        GetRNGstate();
        fn(out__);
        PutRNGstate();
        
        UNPROTECT(1);
        return out;
      }

# runif reads the count and lower bound before a call changes them

    Code
      fn
    Output
      function(n, x) {
          declare(type(n = integer(1)), type(x = double(1)))
          change <- function() {
            n <<- n - 1L
            x <<- x + 1
            7
          }
          runif(n, x, change())
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(n, x, out_) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! args
        integer(c_int), intent(in out) :: n
        real(c_double), intent(in out) :: x
        real(c_double), intent(out) :: out_(n)
      
        ! locals
        integer(c_int) :: tmp1_
        ! manifest end
      
        interface
          function unif_rand() bind(c, name = "unif_rand") result(u)
            use iso_c_binding, only: c_double
            real(c_double) :: u
          end function unif_rand
        end interface
      
      
      
        block
          real(c_double) :: btmp1_
          integer(c_int) :: btmp2_
          real(c_double) :: btmp3_
      
          btmp2_ = n
          btmp3_ = x
          call change(btmp1_)
          out_ = [((btmp3_ + (unif_rand() * (btmp1_ - btmp3_))), tmp1_=1, btmp2_)]
        end block
      
        contains
          subroutine change(res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(out) :: res
      
            n = (n - 1_c_int)
            x = (x + 1.0_c_double)
            res = 7.0_c_double
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      #include <R_ext/Random.h>
      
      
      extern void fn(
        int* const n__,
        double* const x__,
        double* const out___);
      
      SEXP fn_(SEXP _args) {
        // n
        _args = CDR(_args);
        SEXP n = CAR(_args);
        if (TYPEOF(n) != INTSXP) {
          Rf_error("typeof(n) must be 'integer', not '%s'", Rf_type2char(TYPEOF(n)));
        }
        n = Rf_duplicate(n);
        SETCAR(_args, n);
        int* const n__ = INTEGER(n);
        const R_xlen_t n__len_ = Rf_xlength(n);
        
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
        
        if (n__len_ != 1)
          Rf_error("length(n) must be 1, not %0.f",
                    (double)n__len_);
        if (x__len_ != 1)
          Rf_error("length(x) must be 1, not %0.f",
                    (double)x__len_);
        const int _as_int_n = Rf_asInteger(n);
        const R_xlen_t out___len_ = _as_int_n;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        GetRNGstate();
        fn(n__, x__, out___);
        PutRNGstate();
        
        UNPROTECT(1);
        return out_;
      }

# shape inquiries evaluate inline random draws

    Code
      fn
    Output
      function(n, take) {
          declare(type(n = integer(1)), type(take = logical(1)))
          fixed <- length(runif(3L))
          dynamic <- length(runif(n))
          total <- 0L
          if (take) {
            for (i in seq_along(runif(2L))) {
              total <- total + i
            }
          }
          next_draw <- runif(1L)
          list(fixed, dynamic, total, next_draw)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(n, take, fixed, dynamic, total, next_draw) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! args
        integer(c_int), intent(in) :: n
        integer(c_int), intent(in) :: take ! logical
        integer(c_int), intent(out) :: fixed
        integer(c_int), intent(out) :: dynamic
        integer(c_int), intent(out) :: total
        real(c_double), intent(out) :: next_draw
      
        ! locals
        integer(c_int) :: tmp1_
        integer(c_int) :: tmp2_
        integer(c_int) :: tmp3_
        integer(c_int) :: i
        integer(c_int) :: tmp4_
        ! manifest end
      
        interface
          function unif_rand() bind(c, name = "unif_rand") result(u)
            use iso_c_binding, only: c_double
            real(c_double) :: u
          end function unif_rand
        end interface
      
      
        block
          real(c_double) :: btmp1_(3)
      
          btmp1_ = [(unif_rand(), tmp1_=1, 3)]
          fixed = size(btmp1_)
        end block
        block
          real(c_double), allocatable :: btmp1_(:)
      
          allocate(btmp1_(n))
          btmp1_ = [(unif_rand(), tmp2_=1, n)]
          dynamic = size(btmp1_)
        end block
        total = 0_c_int
        if ((take/=0)) then
          block
            real(c_double) :: btmp1_(2)
      
            btmp1_ = [(unif_rand(), tmp3_=1, 2)]
            do tmp4_ = 1, size(btmp1_)
              i = tmp4_
              total = (total + i)
            end do
          end block
        end if
        next_draw = unif_rand()
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      #include <R_ext/Random.h>
      
      
      extern void fn(
        const int* const n__,
        const int* const take__,
        int* const fixed__,
        int* const dynamic__,
        int* const total__,
        double* const next_draw__);
      
      SEXP fn_(SEXP _args) {
        // n
        _args = CDR(_args);
        SEXP n = CAR(_args);
        if (TYPEOF(n) != INTSXP) {
          Rf_error("typeof(n) must be 'integer', not '%s'", Rf_type2char(TYPEOF(n)));
        }
        const int* const n__ = INTEGER(n);
        const R_xlen_t n__len_ = Rf_xlength(n);
        
        // take
        _args = CDR(_args);
        SEXP take = CAR(_args);
        if (TYPEOF(take) != LGLSXP) {
          Rf_error("typeof(take) must be 'logical', not '%s'", Rf_type2char(TYPEOF(take)));
        }
        const int* const take__ = LOGICAL(take);
        const R_xlen_t take__len_ = Rf_xlength(take);
        
        if (n__len_ != 1)
          Rf_error("length(n) must be 1, not %0.f",
                    (double)n__len_);
        if (take__len_ != 1)
          Rf_error("length(take) must be 1, not %0.f",
                    (double)take__len_);
        const R_xlen_t fixed__len_ = (1);
        SEXP fixed = PROTECT(Rf_allocVector(INTSXP, fixed__len_));
        int* fixed__ = INTEGER(fixed);
        const R_xlen_t dynamic__len_ = (1);
        SEXP dynamic = PROTECT(Rf_allocVector(INTSXP, dynamic__len_));
        int* dynamic__ = INTEGER(dynamic);
        const R_xlen_t total__len_ = (1);
        SEXP total = PROTECT(Rf_allocVector(INTSXP, total__len_));
        int* total__ = INTEGER(total);
        const R_xlen_t next_draw__len_ = (1);
        SEXP next_draw = PROTECT(Rf_allocVector(REALSXP, next_draw__len_));
        double* next_draw__ = REAL(next_draw);
        
        GetRNGstate();
        fn(
          n__,
          take__,
          fixed__,
          dynamic__,
          total__,
          next_draw__);
        PutRNGstate();
        
        SEXP _ans = PROTECT(Rf_allocVector(VECSXP, 4));
        SET_VECTOR_ELT(_ans, 0, fixed);
        SET_VECTOR_ELT(_ans, 1, dynamic);
        SET_VECTOR_ELT(_ans, 2, total);
        SET_VECTOR_ELT(_ans, 3, next_draw);
        UNPROTECT(5);
        return _ans;
      }

