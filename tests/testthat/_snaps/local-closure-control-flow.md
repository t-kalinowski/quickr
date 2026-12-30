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

# a call can read its destination through a capture

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(n)))
          backwards <- function() rev(x)
          x <- backwards()
          x
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, x__len_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_null_char, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_ptrdiff_t), intent(in), value :: x__len_
      
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        real(c_double), intent(in out) :: x(x__len_)
        ! manifest end
      
      
      
        block
          real(c_double), allocatable :: btmp1_(:)
      
          allocate(btmp1_(size(x, 1, kind=c_ptrdiff_t)))
          call backwards(btmp1_)
          if (quickr_err_msg(1) /= c_null_char) return
          x = btmp1_
        end block
      
        contains
          subroutine backwards(res)
            use iso_c_binding, only: c_double, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(out) :: res(:)
      
      
            if (size(x(size(x):1:-1), 1, kind=c_ptrdiff_t) /= size(res, 1, kind=c_ptrdiff_t)) then
              call quickr_set_error_msg("closure result shape does not match output shape")
              return
            end if
            res = x(size(x):1:-1)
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
        
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(x__, x__len_, quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        return x;
      }

# a captured result uses the stored length after its size is rebound

    Code
      fn
    Output
      function(n, x) {
          declare(type(n = integer(1)), type(x = double(n)))
          n <- n + 1L
          step <- function() x + 1
          x <- step()
          x
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(n, x, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_int, c_null_char, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        integer(c_int), intent(in out) :: n
        real(c_double), intent(in out) :: x(n)
        ! manifest end
      
      
        n = (n + 1_c_int)
      
        block
          real(c_double), allocatable :: btmp1_(:)
      
          allocate(btmp1_(size(x, 1, kind=c_ptrdiff_t)))
          call step(btmp1_)
          if (quickr_err_msg(1) /= c_null_char) return
          x = btmp1_
        end block
      
        contains
          subroutine step(res)
            use iso_c_binding, only: c_double, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(out) :: res(:)
      
      
            if (size((x + 1.0_c_double), 1, kind=c_ptrdiff_t) /= size(res, 1, kind=c_ptrdiff_t)) then
              call quickr_set_error_msg("closure result shape does not match output shape")
              return
            end if
            res = (x + 1.0_c_double)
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
        int* const n__,
        double* const x__,
        char* quickr_err_msg);
      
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
        const int _as_int_n = Rf_asInteger(n);
        if (_as_int_n != x__len_)
          Rf_error("length(x) must equal n,"
                   " but are %0.f and %0.f",
                    (double)x__len_, (double)_as_int_n);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(n__, x__, quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        return x;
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

# closure expression results use stored input dimensions

    Code
      fn
    Output
      function(n, x) {
          declare(type(n = integer(1)), type(x = double(n)))
          n <- n + 1L
          step <- function() x + 1
          x <- (step())
          x
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(n, x, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_int, c_null_char, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        integer(c_int), intent(in out) :: n
        real(c_double), intent(in out) :: x(n)
        ! manifest end
      
      
        n = (n + 1_c_int)
      
        block
          real(c_double), allocatable :: btmp1_(:)
      
          allocate(btmp1_(size(x, 1, kind=c_ptrdiff_t)))
          call step(btmp1_)
          if (quickr_err_msg(1) /= c_null_char) return
          if ((size(x, 1, kind=c_ptrdiff_t)) /= (size((btmp1_), 1, kind=c_ptrdiff_t))) then
            call quickr_set_error_msg("reassignment must preserve the shape of `x`")
            return
          end if
          x = (btmp1_)
        end block
      
        contains
          subroutine step(res)
            use iso_c_binding, only: c_double, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(out) :: res(:)
      
      
            if (size((x + 1.0_c_double), 1, kind=c_ptrdiff_t) /= size(res, 1, kind=c_ptrdiff_t)) then
              call quickr_set_error_msg("closure result shape does not match output shape")
              return
            end if
            res = (x + 1.0_c_double)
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
        int* const n__,
        double* const x__,
        char* quickr_err_msg);
      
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
        const int _as_int_n = Rf_asInteger(n);
        if (_as_int_n != x__len_)
          Rf_error("length(x) must equal n,"
                   " but are %0.f and %0.f",
                    (double)x__len_, (double)_as_int_n);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(n__, x__, quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        return x;
      }

---

    Code
      fn
    Output
      function(n, x, y) {
          declare(type(n = integer(1)), type(x = double(n)), type(y = double(4)))
          n <- n + 1L
          step <- function(y) y + 1
          outer <- function(x, a) step(a) + step(a + 1)
          sum(step(x)) + sum(step(x + 1)) + sum(outer(y, x))
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(n, x, y, out_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_int, c_null_char, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        integer(c_int), intent(in out) :: n
        real(c_double), intent(in) :: x(n)
        real(c_double), intent(in) :: y(4)
        real(c_double), intent(out) :: out_
        ! manifest end
      
      
        n = (n + 1_c_int)
      
      
        block
          real(c_double), allocatable :: btmp1_(:)
          real(c_double), allocatable :: btmp2_(:)
          real(c_double), allocatable :: btmp3_(:)
      
          allocate(btmp1_(size(x, 1, kind=c_ptrdiff_t)))
          call step(x, btmp1_)
          if (quickr_err_msg(1) /= c_null_char) return
          allocate(btmp2_(size(x, 1, kind=c_ptrdiff_t)))
          call step((x + 1.0_c_double), btmp2_)
          if (quickr_err_msg(1) /= c_null_char) return
          allocate(btmp3_(size(x, 1, kind=c_ptrdiff_t)))
          call outer(y, x, btmp3_)
          if (quickr_err_msg(1) /= c_null_char) return
          out_ = ((sum(btmp1_) + sum(btmp2_)) + sum(btmp3_))
        end block
      
        contains
          subroutine step(y, res)
            use iso_c_binding, only: c_double, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(in) :: y(:)
            real(c_double), intent(out) :: res(:)
      
      
            if (size((y + 1.0_c_double), 1, kind=c_ptrdiff_t) /= size(res, 1, kind=c_ptrdiff_t)) then
              call quickr_set_error_msg("closure result shape does not match output shape")
              return
            end if
            res = (y + 1.0_c_double)
          end subroutine
          subroutine outer(x, a, res)
            use iso_c_binding, only: c_double, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(in) :: x(:)
            real(c_double), intent(in) :: a(:)
            real(c_double), intent(out) :: res(:)
      
      
            block
              real(c_double), allocatable :: btmp1_(:)
              real(c_double), allocatable :: btmp2_(:)
      
              allocate(btmp1_(size(a, 1, kind=c_ptrdiff_t)))
              call step(a, btmp1_)
              if (quickr_err_msg(1) /= c_null_char) return
              allocate(btmp2_(size(a, 1, kind=c_ptrdiff_t)))
              call step((a + 1.0_c_double), btmp2_)
              if (quickr_err_msg(1) /= c_null_char) return
              if (size(btmp1_, kind=c_ptrdiff_t) /= size(btmp2_, kind=c_ptrdiff_t)) then
          call quickr_set_error_msg("elementwise vector operations require equal lengths or a scalar operand; R-style recycling is not&
          & supported")
                return
              end if
              if (size((btmp1_ + btmp2_), 1, kind=c_ptrdiff_t) /= size(res, 1, kind=c_ptrdiff_t)) then
                call quickr_set_error_msg("closure result shape does not match output shape")
                return
              end if
              res = (btmp1_ + btmp2_)
            end block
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
        int* const n__,
        const double* const x__,
        const double* const y__,
        double* const out___,
        char* quickr_err_msg);
      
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
        const double* const x__ = REAL(x);
        const R_xlen_t x__len_ = Rf_xlength(x);
        
        // y
        _args = CDR(_args);
        SEXP y = CAR(_args);
        if (TYPEOF(y) != REALSXP) {
          Rf_error("typeof(y) must be 'double', not '%s'", Rf_type2char(TYPEOF(y)));
        }
        const double* const y__ = REAL(y);
        const R_xlen_t y__len_ = Rf_xlength(y);
        
        if (n__len_ != 1)
          Rf_error("length(n) must be 1, not %0.f",
                    (double)n__len_);
        const int _as_int_n = Rf_asInteger(n);
        if (_as_int_n != x__len_)
          Rf_error("length(x) must equal n,"
                   " but are %0.f and %0.f",
                    (double)x__len_, (double)_as_int_n);
        if (y__len_ != 4)
          Rf_error("length(y) must be 4, not %0.f",
                    (double)y__len_);
        const R_xlen_t out___len_ = (1);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(
          n__,
          x__,
          y__,
          out___,
          quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        UNPROTECT(1);
        return out_;
      }

---

    Code
      fn
    Output
      function(n, x) {
          declare(type(n = integer(1)), type(x = double(n)))
          n <- n + 1L
          step <- function() {
            y <- x
            c(y, y)
          }
          sum(step())
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(n, x, out_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_int, c_null_char, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        integer(c_int), intent(in out) :: n
        real(c_double), intent(in) :: x(n)
        real(c_double), intent(out) :: out_
        ! manifest end
      
      
        n = (n + 1_c_int)
      
        block
          real(c_double), allocatable :: btmp1_(:)
      
          allocate(btmp1_((size(x, 1, kind=c_ptrdiff_t) + size(x, 1, kind=c_ptrdiff_t))))
          call step(btmp1_)
          if (quickr_err_msg(1) /= c_null_char) return
          out_ = sum(btmp1_)
        end block
      
        contains
          subroutine step(res)
            use iso_c_binding, only: c_double, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(out) :: res(:)
            real(c_double) :: y(size(x, 1, kind=c_ptrdiff_t))
      
            y = x
            if (size([ y, y ], 1, kind=c_ptrdiff_t) /= size(res, 1, kind=c_ptrdiff_t)) then
              call quickr_set_error_msg("closure result shape does not match output shape")
              return
            end if
            res = [ y, y ]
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
        int* const n__,
        const double* const x__,
        double* const out___,
        char* quickr_err_msg);
      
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
        const double* const x__ = REAL(x);
        const R_xlen_t x__len_ = Rf_xlength(x);
        
        if (n__len_ != 1)
          Rf_error("length(n) must be 1, not %0.f",
                    (double)n__len_);
        const int _as_int_n = Rf_asInteger(n);
        if (_as_int_n != x__len_)
          Rf_error("length(x) must equal n,"
                   " but are %0.f and %0.f",
                    (double)x__len_, (double)_as_int_n);
        const R_xlen_t out___len_ = (1);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(
          n__,
          x__,
          out___,
          quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        UNPROTECT(1);
        return out_;
      }

