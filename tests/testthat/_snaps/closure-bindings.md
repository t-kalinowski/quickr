# a loop carries the last closure call result into the next iteration

    Code
      fn
    Output
      function(x, n) {
          declare(type(x = double(1)), type(n = integer(1)))
          inc <- function(n) n + 1
          wrap <- function(v) {
            for (i in seq_len(n)) {
              v <- inc(v)
            }
            v
          }
          wrap(x)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, n, out_) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(in) :: x
        integer(c_int), intent(in) :: n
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
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(in) :: v
            real(c_double), intent(out) :: res
            real(c_double) :: v__local_
            integer(c_int) :: i
            integer(c_int) :: ctmp1_
      
            v__local_ = v
            do ctmp1_ = 1, n
              i = ctmp1_
              block
                real(c_double) :: btmp1_
      
                call inc(v__local_, btmp1_)
      
                v__local_ = btmp1_
              end block
            end do
            res = v__local_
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
        const int* const n__,
        double* const out___);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != REALSXP) {
          Rf_error("typeof(x) must be 'double', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        const double* const x__ = REAL(x);
        const R_xlen_t x__len_ = Rf_xlength(x);
        
        // n
        _args = CDR(_args);
        SEXP n = CAR(_args);
        if (TYPEOF(n) != INTSXP) {
          Rf_error("typeof(n) must be 'integer', not '%s'", Rf_type2char(TYPEOF(n)));
        }
        const int* const n__ = INTEGER(n);
        const R_xlen_t n__len_ = Rf_xlength(n);
        
        if (x__len_ != 1)
          Rf_error("length(x) must be 1, not %0.f",
                    (double)x__len_);
        if (n__len_ != 1)
          Rf_error("length(n) must be 1, not %0.f",
                    (double)n__len_);
        const R_xlen_t out___len_ = (1);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(x__, n__, out___);
        
        UNPROTECT(1);
        return out_;
      }

# callbacks and replacements update a local copy across iterations

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(n)))
          map <- function(v) {
            for (i in seq_len(3L)) {
              v <- sapply(v, function(a) a + 1)
            }
            v
          }
          edit <- function(v) {
            for (i in seq_along(v)) {
              v[i] <- v[i] + 1
            }
            v
          }
          y <- map(x)
          z <- edit(x)
          list(x, y, z)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, y, z, x__len_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_null_char, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_ptrdiff_t), intent(in), value :: x__len_
      
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        real(c_double), intent(in out) :: x(x__len_)
        real(c_double), intent(out) :: y(x__len_)
        real(c_double), intent(out) :: z(x__len_)
        ! manifest end
      
      
      
      
        call map(x, y)
        if (quickr_err_msg(1) /= c_null_char) return
        call edit(x, z)
        if (quickr_err_msg(1) /= c_null_char) return
      
        contains
          subroutine closure1_(a, res)
            use iso_c_binding, only: c_double
            implicit none
      
            real(c_double), intent(in) :: a
            real(c_double), intent(out) :: res
      
      
            res = (a + 1.0_c_double)
          end subroutine
          subroutine map(v, res)
            use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(in) :: v(:)
            real(c_double), intent(out) :: res(:)
            real(c_double) :: v__local_(size(v, 1, kind=c_ptrdiff_t))
            integer(c_int) :: i
            integer(c_int) :: ctmp1_
            real(c_double) :: ctmp2_(size(v__local_, 1, kind=c_ptrdiff_t))
            integer(c_int) :: ctmp3_
      
            v__local_ = v
            do ctmp1_ = 1, 3_c_int
              i = ctmp1_
              ctmp2_ = v__local_
              do ctmp3_ = 1_c_int, size(ctmp2_)
                call closure1_(ctmp2_(ctmp3_), v__local_(ctmp3_))
      
              end do
            end do
            if (size(v__local_, 1, kind=c_ptrdiff_t) /= size(res, 1, kind=c_ptrdiff_t)) then
              call quickr_set_error_msg("closure result shape does not match output shape")
              return
            end if
            res = v__local_
          end subroutine
          subroutine edit(v, res)
            use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(in) :: v(:)
            real(c_double), intent(out) :: res(:)
            real(c_double) :: v__local_(size(v, 1, kind=c_ptrdiff_t))
            integer(c_int) :: i
            integer(c_int) :: ctmp1_
      
            v__local_ = v
            do ctmp1_ = 1, size(v__local_)
              i = ctmp1_
              v__local_(i) = (v__local_(i) + 1.0_c_double)
            end do
            if (size(v__local_, 1, kind=c_ptrdiff_t) /= size(res, 1, kind=c_ptrdiff_t)) then
              call quickr_set_error_msg("closure result shape does not match output shape")
              return
            end if
            res = v__local_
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
        double* const y__,
        double* const z__,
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
        
        const R_xlen_t y__len_ = x__len_;
        SEXP y = PROTECT(Rf_allocVector(REALSXP, y__len_));
        double* y__ = REAL(y);
        const R_xlen_t z__len_ = x__len_;
        SEXP z = PROTECT(Rf_allocVector(REALSXP, z__len_));
        double* z__ = REAL(z);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(
          x__,
          y__,
          z__,
          x__len_,
          quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        SEXP _ans = PROTECT(Rf_allocVector(VECSXP, 3));
        SET_VECTOR_ELT(_ans, 0, x);
        SET_VECTOR_ELT(_ans, 1, y);
        SET_VECTOR_ELT(_ans, 2, z);
        UNPROTECT(3);
        return _ans;
      }

# while and repeat see the most recent value of a formal

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(1)))
          f <- function(v) {
            i <- 0L
            while (v < 12 && i < 3L) {
              v <- v + 1
              i <- i + 1L
            }
            v
          }
          g <- function(v) {
            i <- 0L
            repeat {
              v <- v + 1
              i <- i + 1L
              if (i == 3L) break
            }
            v
          }
          c(f(x), g(x))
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
        real(c_double), intent(out) :: out_(2)
        ! manifest end
      
      
      
      
        block
          real(c_double) :: btmp1_
          real(c_double) :: btmp2_
      
          call f(x, btmp1_)
          call g(x, btmp2_)
          out_ = [ btmp1_, btmp2_ ]
        end block
      
        contains
          subroutine f(v, res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(in) :: v
            real(c_double), intent(out) :: res
            real(c_double) :: v__local_
            integer(c_int) :: i
      
            v__local_ = v
            i = 0_c_int
            do while ((v__local_ < 12.0_c_double) .and. (i < 3_c_int))
              v__local_ = (v__local_ + 1.0_c_double)
              i = (i + 1_c_int)
            end do
            res = v__local_
          end subroutine
          subroutine g(v, res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(in) :: v
            real(c_double), intent(out) :: res
            real(c_double) :: v__local_
            integer(c_int) :: i
      
            v__local_ = v
            i = 0_c_int
            do
              v__local_ = (v__local_ + 1.0_c_double)
              i = (i + 1_c_int)
              if ((i == 3_c_int)) then
                exit
              end if
            end do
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
        const R_xlen_t out___len_ = 2;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(x__, out___);
        
        UNPROTECT(1);
        return out_;
      }

# both arms start with the incoming closure argument

    Code
      fn
    Output
      function(x, flag) {
          declare(type(x = double(1)), type(flag = logical(1)))
          inc <- function(n) n + 1
          wrap <- function(v) {
            if (flag) {
              v <- inc(v)
            } else {
              v <- v + 2
            }
            v
          }
          wrap(x)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, flag, out_) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(in) :: x
        integer(c_int), intent(in) :: flag ! logical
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
      
            v__local_ = v
            if ((flag/=0)) then
              block
                real(c_double) :: btmp1_
      
                call inc(v__local_, btmp1_)
      
                v__local_ = btmp1_
              end block
            else
              v__local_ = (v__local_ + 2.0_c_double)
            end if
            res = v__local_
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
        const int* const flag__,
        double* const out___);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != REALSXP) {
          Rf_error("typeof(x) must be 'double', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        const double* const x__ = REAL(x);
        const R_xlen_t x__len_ = Rf_xlength(x);
        
        // flag
        _args = CDR(_args);
        SEXP flag = CAR(_args);
        if (TYPEOF(flag) != LGLSXP) {
          Rf_error("typeof(flag) must be 'logical', not '%s'", Rf_type2char(TYPEOF(flag)));
        }
        const int* const flag__ = LOGICAL(flag);
        const R_xlen_t flag__len_ = Rf_xlength(flag);
        
        if (x__len_ != 1)
          Rf_error("length(x) must be 1, not %0.f",
                    (double)x__len_);
        if (flag__len_ != 1)
          Rf_error("length(flag) must be 1, not %0.f",
                    (double)flag__len_);
        const R_xlen_t out___len_ = (1);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(x__, flag__, out___);
        
        UNPROTECT(1);
        return out_;
      }

# a loop can edit its own copy of a captured array

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(n)))
          edit <- function() {
            {
              x[1L] <<- 9
              for (i in seq_along(x)) {
                x[i] <- x[i] + 1
              }
            }
            x
          }
          y <- edit()
          list(x, y)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, y, x__len_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_null_char, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_ptrdiff_t), intent(in), value :: x__len_
      
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        real(c_double), intent(in out) :: x(x__len_)
        real(c_double), intent(out) :: y(x__len_)
        ! manifest end
      
      
      
        call edit(y)
        if (quickr_err_msg(1) /= c_null_char) return
      
        contains
          subroutine edit(res)
            use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(out) :: res(:)
            real(c_double) :: x__local_(size(x, 1, kind=c_ptrdiff_t))
            integer(c_int) :: i
            integer(c_int) :: ctmp1_
      
            x(1_c_int) = 9.0_c_double
            x__local_ = x
            do ctmp1_ = 1, size(x__local_)
              i = ctmp1_
              x__local_(i) = (x__local_(i) + 1.0_c_double)
            end do
            if (size(x__local_, 1, kind=c_ptrdiff_t) /= size(res, 1, kind=c_ptrdiff_t)) then
              call quickr_set_error_msg("closure result shape does not match output shape")
              return
            end if
            res = x__local_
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
        double* const y__,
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
        
        const R_xlen_t y__len_ = x__len_;
        SEXP y = PROTECT(Rf_allocVector(REALSXP, y__len_));
        double* y__ = REAL(y);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(
          x__,
          y__,
          x__len_,
          quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        SEXP _ans = PROTECT(Rf_allocVector(VECSXP, 2));
        SET_VECTOR_ELT(_ans, 0, x);
        SET_VECTOR_ELT(_ans, 1, y);
        UNPROTECT(2);
        return _ans;
      }

# an unconditional loop overwrite can change a capture's shape

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(3)))
          overwrite <- function() {
            for (i in seq_len(1L)) {
              x <- 1
            }
            x
          }
          overwrite()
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
        real(c_double), intent(out) :: out_
        ! manifest end
      
      
      
        call overwrite(out_)
      
        contains
          subroutine overwrite(res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(out) :: res
            integer(c_int) :: i
            integer(c_int) :: ctmp1_
            real(c_double) :: x__local_
      
            do ctmp1_ = 1, 1_c_int
              i = ctmp1_
              x__local_ = 1.0_c_double
            end do
            res = x__local_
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
        const R_xlen_t out___len_ = (1);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(x__, out___);
        
        UNPROTECT(1);
        return out_;
      }

# a host write and a single read leave the local shape independent

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(3)))
          edit <- function() {
            for (i in 1L:2L) {
              x[i] <<- 9
              x <- 1
            }
            x
          }
          once <- function() {
            for (i in seq_len(1L)) {
              x <- sum(x)
            }
            x
          }
          value <- edit()
          total <- once()
          list(x, value, total)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, value, total) bind(c)
        use iso_c_binding, only: c_double
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(in out) :: x(3)
        real(c_double), intent(out) :: value
        real(c_double), intent(out) :: total
        ! manifest end
      
      
      
      
        call edit(value)
      
        call once(total)
      
        contains
          subroutine edit(res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(out) :: res
            integer(c_int) :: i
            integer(c_int) :: ctmp1_
            real(c_double) :: x__local_
      
            do ctmp1_ = 1_c_int, 2_c_int, sign(1, 2_c_int-1_c_int)
              i = ctmp1_
              x(i) = 9.0_c_double
              x__local_ = 1.0_c_double
            end do
            res = x__local_
          end subroutine
          subroutine once(res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(out) :: res
            integer(c_int) :: i
            integer(c_int) :: ctmp1_
            real(c_double) :: x__local_
      
            do ctmp1_ = 1, 1_c_int
              i = ctmp1_
              x__local_ = sum(x)
            end do
            res = x__local_
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(
        double* const x__,
        double* const value__,
        double* const total__);
      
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
        
        if (x__len_ != 3)
          Rf_error("length(x) must be 3, not %0.f",
                    (double)x__len_);
        const R_xlen_t value__len_ = (1);
        SEXP value = PROTECT(Rf_allocVector(REALSXP, value__len_));
        double* value__ = REAL(value);
        const R_xlen_t total__len_ = (1);
        SEXP total = PROTECT(Rf_allocVector(REALSXP, total__len_));
        double* total__ = REAL(total);
        
        fn(x__, value__, total__);
        
        SEXP _ans = PROTECT(Rf_allocVector(VECSXP, 3));
        SET_VECTOR_ELT(_ans, 0, x);
        SET_VECTOR_ELT(_ans, 1, value);
        SET_VECTOR_ELT(_ans, 2, total);
        UNPROTECT(3);
        return _ans;
      }

# a loop exit keeps the assignments that reached it

    Code
      fn
    Output
      function(x, skip) {
          declare(type(x = double(3)), type(skip = logical(1)))
          once <- function() {
            repeat {
              x <- sum(x)
              break
            }
            x
          }
          last <- function() {
            for (i in 1L:2L) {
              x <- i
              if (skip) {
                next
              }
              x <- i + 1L
            }
            x
          }
          early <- function() {
            for (i in 1L:2L) {
              if (skip) {
                next
              }
              x <- c(4, 5, 6)
            }
            x
          }
          a <- once()
          b <- last()
          z <- early()
          list(a, b, z)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, skip, a, b, z) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(in) :: x(3)
        integer(c_int), intent(in) :: skip ! logical
        real(c_double), intent(out) :: a
        integer(c_int), intent(out) :: b
        real(c_double), intent(out) :: z(3)
        ! manifest end
      
      
      
      
      
        call once(a)
      
        call last(b)
      
        call early(z)
      
        contains
          subroutine once(res)
            use iso_c_binding, only: c_double
            implicit none
      
            real(c_double), intent(out) :: res
            real(c_double) :: x__local_
      
            do
              x__local_ = sum(x)
              exit
            end do
            res = x__local_
          end subroutine
          subroutine last(res)
            use iso_c_binding, only: c_int
            implicit none
      
            integer(c_int), intent(out) :: res
            integer(c_int) :: i
            integer(c_int) :: ctmp1_
            integer(c_int) :: x__local_
      
            do ctmp1_ = 1_c_int, 2_c_int, sign(1, 2_c_int-1_c_int)
              i = ctmp1_
              x__local_ = i
              if ((skip/=0)) then
                cycle
              end if
              x__local_ = (i + 1_c_int)
            end do
            res = x__local_
          end subroutine
          subroutine early(res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(out) :: res(:)
            real(c_double) :: x__local_(3)
            integer(c_int) :: i
            integer(c_int) :: ctmp1_
      
            x__local_ = x
            do ctmp1_ = 1_c_int, 2_c_int, sign(1, 2_c_int-1_c_int)
              i = ctmp1_
              if ((skip/=0)) then
                cycle
              end if
              x__local_ = [ 4.0_c_double, 5.0_c_double, 6.0_c_double ]
            end do
            res = x__local_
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
        const int* const skip__,
        double* const a__,
        int* const b__,
        double* const z__);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != REALSXP) {
          Rf_error("typeof(x) must be 'double', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        const double* const x__ = REAL(x);
        const R_xlen_t x__len_ = Rf_xlength(x);
        
        // skip
        _args = CDR(_args);
        SEXP skip = CAR(_args);
        if (TYPEOF(skip) != LGLSXP) {
          Rf_error("typeof(skip) must be 'logical', not '%s'", Rf_type2char(TYPEOF(skip)));
        }
        const int* const skip__ = LOGICAL(skip);
        const R_xlen_t skip__len_ = Rf_xlength(skip);
        
        if (x__len_ != 3)
          Rf_error("length(x) must be 3, not %0.f",
                    (double)x__len_);
        if (skip__len_ != 1)
          Rf_error("length(skip) must be 1, not %0.f",
                    (double)skip__len_);
        const R_xlen_t a__len_ = (1);
        SEXP a = PROTECT(Rf_allocVector(REALSXP, a__len_));
        double* a__ = REAL(a);
        const R_xlen_t b__len_ = (1);
        SEXP b = PROTECT(Rf_allocVector(INTSXP, b__len_));
        int* b__ = INTEGER(b);
        const R_xlen_t z__len_ = 3;
        SEXP z = PROTECT(Rf_allocVector(REALSXP, z__len_));
        double* z__ = REAL(z);
        
        fn(
          x__,
          skip__,
          a__,
          b__,
          z__);
        
        SEXP _ans = PROTECT(Rf_allocVector(VECSXP, 3));
        SET_VECTOR_ELT(_ans, 0, a);
        SET_VECTOR_ELT(_ans, 1, b);
        SET_VECTOR_ELT(_ans, 2, z);
        UNPROTECT(4);
        return _ans;
      }

# a capture follows host updates until the first local assignment

    Code
      fn
    Output
      function(x, flag) {
          declare(type(x = double(3)), type(flag = logical(1)))
          edit <- function() {
            if (flag) {
              x[1L] <<- 9
              for (i in seq_len(2L)) {
                x[i] <- x[i] + 1
              }
            }
            x[2L] <<- 8
            x
          }
          y <- edit()
          list(x, y)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, flag, y) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(in out) :: x(3)
        integer(c_int), intent(in) :: flag ! logical
        real(c_double), intent(out) :: y(3)
      
        ! targets
        target :: x
        ! manifest end
      
      
      
        call edit(y)
      
        contains
          subroutine edit(res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(out) :: res(:)
            real(c_double), pointer, contiguous :: x__local_(:)
            real(c_double), target :: x__copy_(3)
            integer(c_int) :: i
            integer(c_int) :: ctmp1_
      
            x__local_ => x
            if ((flag/=0)) then
              x(1_c_int) = 9.0_c_double
              do ctmp1_ = 1, 2_c_int
                i = ctmp1_
                if (.not. associated(x__local_, x__copy_)) then
                  x__copy_ = x__local_
                  x__local_ => x__copy_
                end if
                x__local_(i) = (x__local_(i) + 1.0_c_double)
              end do
            end if
            x(2_c_int) = 8.0_c_double
            res = x__local_
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(
        double* const x__,
        const int* const flag__,
        double* const y__);
      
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
        
        // flag
        _args = CDR(_args);
        SEXP flag = CAR(_args);
        if (TYPEOF(flag) != LGLSXP) {
          Rf_error("typeof(flag) must be 'logical', not '%s'", Rf_type2char(TYPEOF(flag)));
        }
        const int* const flag__ = LOGICAL(flag);
        const R_xlen_t flag__len_ = Rf_xlength(flag);
        
        if (x__len_ != 3)
          Rf_error("length(x) must be 3, not %0.f",
                    (double)x__len_);
        if (flag__len_ != 1)
          Rf_error("length(flag) must be 1, not %0.f",
                    (double)flag__len_);
        const R_xlen_t y__len_ = 3;
        SEXP y = PROTECT(Rf_allocVector(REALSXP, y__len_));
        double* y__ = REAL(y);
        
        fn(x__, flag__, y__);
        
        SEXP _ans = PROTECT(Rf_allocVector(VECSXP, 2));
        SET_VECTOR_ELT(_ans, 0, x);
        SET_VECTOR_ELT(_ans, 1, y);
        UNPROTECT(2);
        return _ans;
      }

# a local write changes which value a superassignment reads

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(1)))
          edit <- function() {
            for (i in seq_len(3L)) {
              x <<- x + 1
              x <- x + 2
            }
            x
          }
          y <- edit()
          list(x, y)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, y) bind(c)
        use iso_c_binding, only: c_double
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(in out) :: x
        real(c_double), intent(out) :: y
      
        ! targets
        target :: x
        ! manifest end
      
      
      
        call edit(y)
      
        contains
          subroutine edit(res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(out) :: res
            real(c_double), pointer :: x__local_
            real(c_double), target :: x__copy_
            integer(c_int) :: i
            integer(c_int) :: ctmp1_
      
            x__local_ => x
            do ctmp1_ = 1, 3_c_int
              i = ctmp1_
              x = (x__local_ + 1.0_c_double)
              x__copy_ = (x__local_ + 2.0_c_double)
              x__local_ => x__copy_
            end do
            res = x__local_
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(double* const x__, double* const y__);
      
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
        
        if (x__len_ != 1)
          Rf_error("length(x) must be 1, not %0.f",
                    (double)x__len_);
        const R_xlen_t y__len_ = (1);
        SEXP y = PROTECT(Rf_allocVector(REALSXP, y__len_));
        double* y__ = REAL(y);
        
        fn(x__, y__);
        
        SEXP _ans = PROTECT(Rf_allocVector(VECSXP, 2));
        SET_VECTOR_ELT(_ans, 0, x);
        SET_VECTOR_ELT(_ans, 1, y);
        UNPROTECT(2);
        return _ans;
      }

# matrix products keep their input after a captured matrix becomes local

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(2, 2)))
          edit <- function() {
            for (i in seq_len(2L)) {
              x[1L, 1L] <<- 3
              x <- x %*% x
            }
            x
          }
          y <- edit()
          list(x, y)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, y) bind(c)
        use iso_c_binding, only: c_double
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(in out) :: x(2, 2)
        real(c_double), intent(out) :: y(2, 2)
      
        ! targets
        target :: x
        ! manifest end
      
      
      
        call edit(y)
      
        contains
          subroutine edit(res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(out) :: res(:, :)
            real(c_double), pointer, contiguous :: x__local_(:, :)
            real(c_double), target :: x__copy_(2, 2)
            integer(c_int) :: i
            integer(c_int) :: ctmp1_
      
            x__local_ => x
            do ctmp1_ = 1, 2_c_int
              i = ctmp1_
              x(1_c_int, 1_c_int) = 3.0_c_double
              block
                real(c_double) :: btmp1_(2, 2)
      
          call dgemm('N','N', int(2, kind=c_int), int(2, kind=c_int), int(2, kind=c_int), 1.0_c_double, x__local_, int(2, kind=c_int),&
          & x__local_, int(2, kind=c_int), 0.0_c_double, btmp1_, int(2, kind=c_int))
                x__copy_ = btmp1_
                x__local_ => x__copy_
              end block
            end do
            res = x__local_
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(double* const x__, double* const y__);
      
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
        
        if (x__dim_1_ != 2)
          Rf_error("dim(x)[1] must be 2, not %0.f",
                    (double)x__dim_1_);
        if (x__dim_2_ != 2)
          Rf_error("dim(x)[2] must be 2, not %0.f",
                    (double)x__dim_2_);
        const R_xlen_t y__len_ = (2) * (2);
        SEXP y = PROTECT(Rf_allocVector(REALSXP, y__len_));
        double* y__ = REAL(y);
        {
          const SEXP _dim_sexp = PROTECT(Rf_allocVector(INTSXP, 2));
          int* const _dim = INTEGER(_dim_sexp);
          _dim[0] = 2;
          _dim[1] = 2;
          Rf_dimgets(y, _dim_sexp);
        }
        
        fn(x__, y__);
        
        SEXP _ans = PROTECT(Rf_allocVector(VECSXP, 2));
        SET_VECTOR_ELT(_ans, 0, x);
        SET_VECTOR_ELT(_ans, 1, y);
        UNPROTECT(3);
        return _ans;
      }

# a loop counter shadows a changing host only on the taken path

    Code
      fn
    Output
      function(x, flag) {
          declare(type(x = integer(1)), type(flag = logical(1)))
          count <- function() {
            if (flag) {
              for (x in seq_len(3L)) {
                y <- x
              }
            }
            x <<- 9L
            x
          }
          y <- count()
          list(x, y)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, flag, y) bind(c)
        use iso_c_binding, only: c_int
        implicit none
      
        ! manifest start
        ! args
        integer(c_int), intent(in out) :: x
        integer(c_int), intent(in) :: flag ! logical
        integer(c_int), intent(out) :: y
      
        ! targets
        target :: x
        ! manifest end
      
      
      
        call count(y)
      
        contains
          subroutine count(res)
            use iso_c_binding, only: c_int
            implicit none
      
            integer(c_int), intent(out) :: res
            integer(c_int), pointer :: x__local_
            integer(c_int), target :: x__copy_
            integer(c_int) :: ctmp1_
            integer(c_int) :: y
      
            x__local_ => x
            if ((flag/=0)) then
              do ctmp1_ = 1, 3_c_int
                if (.not. associated(x__local_, x__copy_)) then
                  x__copy_ = x__local_
                  x__local_ => x__copy_
                end if
                x__local_ = ctmp1_
                y = x__local_
              end do
            end if
            x = 9_c_int
            res = x__local_
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(
        int* const x__,
        const int* const flag__,
        int* const y__);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != INTSXP) {
          Rf_error("typeof(x) must be 'integer', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        x = Rf_duplicate(x);
        SETCAR(_args, x);
        int* const x__ = INTEGER(x);
        const R_xlen_t x__len_ = Rf_xlength(x);
        
        // flag
        _args = CDR(_args);
        SEXP flag = CAR(_args);
        if (TYPEOF(flag) != LGLSXP) {
          Rf_error("typeof(flag) must be 'logical', not '%s'", Rf_type2char(TYPEOF(flag)));
        }
        const int* const flag__ = LOGICAL(flag);
        const R_xlen_t flag__len_ = Rf_xlength(flag);
        
        if (x__len_ != 1)
          Rf_error("length(x) must be 1, not %0.f",
                    (double)x__len_);
        if (flag__len_ != 1)
          Rf_error("length(flag) must be 1, not %0.f",
                    (double)flag__len_);
        const R_xlen_t y__len_ = (1);
        SEXP y = PROTECT(Rf_allocVector(INTSXP, y__len_));
        int* y__ = INTEGER(y);
        
        fn(x__, flag__, y__);
        
        SEXP _ans = PROTECT(Rf_allocVector(VECSXP, 2));
        SET_VECTOR_ELT(_ans, 0, x);
        SET_VECTOR_ELT(_ans, 1, y);
        UNPROTECT(2);
        return _ans;
      }

# callback input storage uses the captured array's entry size

    Code
      fn
    Output
      function(x, flag) {
          declare(type(x = double(n)), type(flag = logical(1)))
          edit <- function() {
            if (flag) {
              x <- sapply(x, function(a) a + 1)
            }
            x[1L] <<- 8
            x
          }
          y <- edit()
          list(x, y)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, flag, y, x__len_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_int, c_null_char, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_ptrdiff_t), intent(in), value :: x__len_
      
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        real(c_double), intent(in out) :: x(x__len_)
        integer(c_int), intent(in) :: flag ! logical
        real(c_double), intent(out) :: y(x__len_)
      
        ! targets
        target :: x
        ! manifest end
      
      
      
        call edit(y)
        if (quickr_err_msg(1) /= c_null_char) return
      
        contains
          subroutine closure1_(a, res)
            use iso_c_binding, only: c_double
            implicit none
      
            real(c_double), intent(in) :: a
            real(c_double), intent(out) :: res
      
      
            res = (a + 1.0_c_double)
          end subroutine
          subroutine edit(res)
            use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(out) :: res(:)
            real(c_double), pointer, contiguous :: x__local_(:)
            real(c_double), target :: x__copy_(size(x, 1, kind=c_ptrdiff_t))
            integer(c_int) :: ctmp1_
      
            x__local_ => x
            if ((flag/=0)) then
              block
                real(c_double), allocatable :: btmp1_(:)
      
                allocate(btmp1_(size(x__local_, 1, kind=c_ptrdiff_t)))
                do ctmp1_ = 1_c_int, size(x__local_)
                  call closure1_(x__local_(ctmp1_), btmp1_(ctmp1_))
      
                end do
      
      
                x__copy_ = btmp1_
                x__local_ => x__copy_
              end block
            end if
            x(1_c_int) = 8.0_c_double
            if (size(x__local_, 1, kind=c_ptrdiff_t) /= size(res, 1, kind=c_ptrdiff_t)) then
              call quickr_set_error_msg("closure result shape does not match output shape")
              return
            end if
            res = x__local_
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
        const int* const flag__,
        double* const y__,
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
        
        // flag
        _args = CDR(_args);
        SEXP flag = CAR(_args);
        if (TYPEOF(flag) != LGLSXP) {
          Rf_error("typeof(flag) must be 'logical', not '%s'", Rf_type2char(TYPEOF(flag)));
        }
        const int* const flag__ = LOGICAL(flag);
        const R_xlen_t flag__len_ = Rf_xlength(flag);
        
        if (flag__len_ != 1)
          Rf_error("length(flag) must be 1, not %0.f",
                    (double)flag__len_);
        const R_xlen_t y__len_ = x__len_;
        SEXP y = PROTECT(Rf_allocVector(REALSXP, y__len_));
        double* y__ = REAL(y);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(
          x__,
          flag__,
          y__,
          x__len_,
          quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        SEXP _ans = PROTECT(Rf_allocVector(VECSXP, 2));
        SET_VECTOR_ELT(_ans, 0, x);
        SET_VECTOR_ELT(_ans, 1, y);
        UNPROTECT(2);
        return _ans;
      }

# a forwarded capture can still read the enclosing binding

    Code
      fn
    Output
      function(x, flag) {
          declare(type(x = double(1)), type(flag = logical(1)))
          change <- function() {
            x <<- 5
            1
          }
          add <- function(value) value + change()
          forward <- function(value) add(value)
          edit <- function() {
            answer <- add(x)
            if (flag) {
              x <- 8
            }
            x <<- 2
            again <- forward(x)
            x <<- 9
            c(answer, again, x)
          }
          edit()
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, flag, out_) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(in out) :: x
        integer(c_int), intent(in) :: flag ! logical
        real(c_double), intent(out) :: out_(3)
      
        ! targets
        target :: x
        ! manifest end
      
      
      
      
      
      
        call edit(out_)
      
        contains
          subroutine change(res)
            use iso_c_binding, only: c_double
            implicit none
      
            real(c_double), intent(out) :: res
      
            x = 5.0_c_double
            res = 1.0_c_double
          end subroutine
          subroutine add(value, res)
            use iso_c_binding, only: c_double
            implicit none
      
            real(c_double), target :: value
            real(c_double), intent(out) :: res
      
      
            block
              real(c_double) :: btmp1_
              real(c_double) :: btmp2_
      
              btmp2_ = value
              call change(btmp1_)
              res = (btmp2_ + btmp1_)
            end block
          end subroutine
          subroutine forward(value, res)
            use iso_c_binding, only: c_double
            implicit none
      
            real(c_double), target :: value
            real(c_double), intent(out) :: res
      
      
            block
              real(c_double) :: btmp1_
      
              call add(value, btmp1_)
              res = btmp1_
            end block
          end subroutine
          subroutine edit(res)
            use iso_c_binding, only: c_double
            implicit none
      
            real(c_double), intent(out) :: res(:)
            real(c_double), pointer :: x__local_
            real(c_double), target :: x__copy_
            real(c_double) :: answer
            real(c_double) :: again
      
            x__local_ => x
            call add(x__local_, answer)
      
            if ((flag/=0)) then
              x__copy_ = 8.0_c_double
              x__local_ => x__copy_
            end if
            x = 2.0_c_double
            call forward(x__local_, again)
      
            x = 9.0_c_double
            res = [ answer, again, x__local_ ]
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(
        double* const x__,
        const int* const flag__,
        double* const out___);
      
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
        
        // flag
        _args = CDR(_args);
        SEXP flag = CAR(_args);
        if (TYPEOF(flag) != LGLSXP) {
          Rf_error("typeof(flag) must be 'logical', not '%s'", Rf_type2char(TYPEOF(flag)));
        }
        const int* const flag__ = LOGICAL(flag);
        const R_xlen_t flag__len_ = Rf_xlength(flag);
        
        if (x__len_ != 1)
          Rf_error("length(x) must be 1, not %0.f",
                    (double)x__len_);
        if (flag__len_ != 1)
          Rf_error("length(flag) must be 1, not %0.f",
                    (double)flag__len_);
        const R_xlen_t out___len_ = 3;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(x__, flag__, out___);
        
        UNPROTECT(1);
        return out_;
      }

# callbacks keep their input when a capture can still alias it

    Code
      fn
    Output
      function(x, flag) {
          declare(type(x = double(3)), type(flag = logical(1)))
          change <- function(value) {
            x[2L] <<- 9
            value
          }
          edit <- function() {
            if (flag) {
              x[2L] <- 8
            }
            y <- sapply(x, change)
            y
          }
          edit()
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, flag, out_) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(in out) :: x(3)
        integer(c_int), intent(in) :: flag ! logical
        real(c_double), intent(out) :: out_(3)
      
        ! targets
        target :: x
        ! manifest end
      
      
      
      
        call edit(out_)
      
        contains
          subroutine change(value, res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(in) :: value
            real(c_double), intent(out) :: res
      
            x(2_c_int) = 9.0_c_double
            res = value
          end subroutine
          subroutine edit(res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(out) :: res(:)
            real(c_double), pointer, contiguous :: x__local_(:)
            real(c_double), target :: x__copy_(3)
            real(c_double) :: ctmp1_(3)
            integer(c_int) :: ctmp2_
            real(c_double) :: y(3)
      
            x__local_ => x
            if ((flag/=0)) then
              if (.not. associated(x__local_, x__copy_)) then
                x__copy_ = x__local_
                x__local_ => x__copy_
              end if
              x__local_(2_c_int) = 8.0_c_double
            end if
            ctmp1_ = x__local_
            do ctmp2_ = 1_c_int, size(ctmp1_)
              call change(ctmp1_(ctmp2_), y(ctmp2_))
      
            end do
      
      
            res = y
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(
        double* const x__,
        const int* const flag__,
        double* const out___);
      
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
        
        // flag
        _args = CDR(_args);
        SEXP flag = CAR(_args);
        if (TYPEOF(flag) != LGLSXP) {
          Rf_error("typeof(flag) must be 'logical', not '%s'", Rf_type2char(TYPEOF(flag)));
        }
        const int* const flag__ = LOGICAL(flag);
        const R_xlen_t flag__len_ = Rf_xlength(flag);
        
        if (x__len_ != 3)
          Rf_error("length(x) must be 3, not %0.f",
                    (double)x__len_);
        if (flag__len_ != 1)
          Rf_error("length(flag) must be 1, not %0.f",
                    (double)flag__len_);
        const R_xlen_t out___len_ = 3;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(x__, flag__, out___);
        
        UNPROTECT(1);
        return out_;
      }

# a conditional capture follows reallocations until it is local

    Code
      fn
    Output
      function(flag) {
          declare(type(flag = logical(1)), type(x = double(NA)))
          x <- c(1, 2, 3)
          edit <- function() {
            x <<- c(10, 20)
            total <- sum(x)
            x <<- c(1, 2, 3)
            if (flag) {
              x[1L] <- x[1L] + 1
            }
            x[2L] <<- 8
            total + sum(x)
          }
          edit()
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(flag, out_) bind(c)
        use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! args
        integer(c_int), intent(in) :: flag ! logical
        real(c_double), intent(out) :: out_
      
        ! locals
        real(c_double), allocatable :: x(:)
      
        ! targets
        target :: x
        ! manifest end
      
      
        x = [ 1.0_c_double, 2.0_c_double, 3.0_c_double ]
      
        call edit(out_)
      
        contains
          subroutine edit(res)
            use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(out) :: res
            real(c_double), pointer, contiguous :: x__local_(:)
            real(c_double), target, allocatable :: x__copy_(:)
            real(c_double) :: total
      
            x = [ 10.0_c_double, 20.0_c_double ]
            if (.not. allocated(x__copy_)) x__local_ => x
            total = sum(x__local_)
            x = [ 1.0_c_double, 2.0_c_double, 3.0_c_double ]
            if ((flag/=0)) then
              block
                real(c_double) :: btmp1_
      
                if (.not. allocated(x__copy_)) x__local_ => x
                btmp1_ = (x__local_(1_c_int) + 1.0_c_double)
                if (.not. allocated(x__copy_)) x__local_ => x
                if (.not. allocated(x__copy_)) then
                  x__copy_ = x
                  x__local_ => x__copy_
                end if
                x__local_(1_c_int) = btmp1_
              end block
            end if
            x(2_c_int) = 8.0_c_double
            if (.not. allocated(x__copy_)) x__local_ => x
            res = (total + sum(x__local_))
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(const int* const flag__, double* const out___);
      
      SEXP fn_(SEXP _args) {
        // flag
        _args = CDR(_args);
        SEXP flag = CAR(_args);
        if (TYPEOF(flag) != LGLSXP) {
          Rf_error("typeof(flag) must be 'logical', not '%s'", Rf_type2char(TYPEOF(flag)));
        }
        const int* const flag__ = LOGICAL(flag);
        const R_xlen_t flag__len_ = Rf_xlength(flag);
        
        if (flag__len_ != 1)
          Rf_error("length(flag) must be 1, not %0.f",
                    (double)flag__len_);
        const R_xlen_t out___len_ = (1);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(flag__, out___);
        
        UNPROTECT(1);
        return out_;
      }

# a private array can resize independently of its host

    Code
      fn
    Output
      function(flag) {
          declare(type(flag = logical(1)), type(x = double(NA)))
          x <- c(1, 2, 3)
          edit <- function() {
            if (flag) {
              x <- c(10, 20)
            }
            x[1L] <<- 9
            sum(x)
          }
          edit()
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(flag, out_) bind(c)
        use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! args
        integer(c_int), intent(in) :: flag ! logical
        real(c_double), intent(out) :: out_
      
        ! locals
        real(c_double), allocatable :: x(:)
      
        ! targets
        target :: x
        ! manifest end
      
      
        x = [ 1.0_c_double, 2.0_c_double, 3.0_c_double ]
      
        call edit(out_)
      
        contains
          subroutine edit(res)
            use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(out) :: res
            real(c_double), pointer, contiguous :: x__local_(:)
            real(c_double), target, allocatable :: x__copy_(:)
      
            if ((flag/=0)) then
              x__copy_ = [ 10.0_c_double, 20.0_c_double ]
              x__local_ => x__copy_
            end if
            x(1_c_int) = 9.0_c_double
            if (.not. allocated(x__copy_)) x__local_ => x
            res = sum(x__local_)
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(const int* const flag__, double* const out___);
      
      SEXP fn_(SEXP _args) {
        // flag
        _args = CDR(_args);
        SEXP flag = CAR(_args);
        if (TYPEOF(flag) != LGLSXP) {
          Rf_error("typeof(flag) must be 'logical', not '%s'", Rf_type2char(TYPEOF(flag)));
        }
        const int* const flag__ = LOGICAL(flag);
        const R_xlen_t flag__len_ = Rf_xlength(flag);
        
        if (flag__len_ != 1)
          Rf_error("length(flag) must be 1, not %0.f",
                    (double)flag__len_);
        const R_xlen_t out___len_ = (1);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(flag__, out___);
        
        UNPROTECT(1);
        return out_;
      }

# fills and calls size a private array from the replacement

    Code
      fn
    Output
      function(flag) {
          declare(type(flag = logical(1)), type(x = double(NA)))
          x <- c(1, 2, 3)
          pair <- function() c(10, 20)
          edit <- function() {
            if (flag) {
              x <- double(length(x) + 1L)
            }
            x[1L] <<- 9
            first <- sum(x) + length(x)
            x <- sapply(seq_len(3L), function(i) as.double(i))
            second <- sum(x) + length(x)
            x <- pair()
            c(first, second, sum(x))
          }
          edit()
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(flag, out_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_int, c_null_char, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        integer(c_int), intent(in) :: flag ! logical
        real(c_double), intent(out) :: out_(3)
      
        ! locals
        real(c_double), allocatable :: x(:)
      
        ! targets
        target :: x
        ! manifest end
      
      
        x = [ 1.0_c_double, 2.0_c_double, 3.0_c_double ]
      
      
        call edit(out_)
        if (quickr_err_msg(1) /= c_null_char) return
      
        contains
          subroutine closure1_(i, res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            integer(c_int), intent(in) :: i
            real(c_double), intent(out) :: res
      
      
            res = real(i, kind=c_double)
          end subroutine
          subroutine pair(res)
            use iso_c_binding, only: c_double, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(out) :: res(:)
      
      
            if (2 /= size(res, 1, kind=c_ptrdiff_t)) then
              call quickr_set_error_msg("closure result shape does not match output shape")
              return
            end if
            res = [ 10.0_c_double, 20.0_c_double ]
          end subroutine
          subroutine edit(res)
            use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(out) :: res(:)
            real(c_double), pointer, contiguous :: x__local_(:)
            real(c_double), target, allocatable :: x__copy_(:)
            real(c_double) :: first
            integer(c_int) :: ctmp1_
            real(c_double) :: second
      
            if ((flag/=0)) then
              block
                integer(c_ptrdiff_t) :: btmp1_
      
                if (.not. allocated(x__copy_)) x__local_ => x
                if ((size(x__local_, 1, kind=c_ptrdiff_t) + 1) < 0) then
                  call quickr_set_error_msg("invalid 'length' argument")
                  return
                end if
                btmp1_ = (size(x__local_, 1, kind=c_ptrdiff_t) + 1)
                if (allocated(x__copy_)) then
                  if (size(x__copy_, 1, kind=c_ptrdiff_t) /= (btmp1_)) deallocate(x__copy_)
                end if
                if (.not. allocated(x__copy_)) allocate(x__copy_(btmp1_))
                x__copy_ = 0.0_c_double
                x__local_ => x__copy_
              end block
            end if
            x(1_c_int) = 9.0_c_double
            if (.not. allocated(x__copy_)) x__local_ => x
            if (.not. allocated(x__copy_)) x__local_ => x
            first = (sum(x__local_) + size(x__local_))
            block
              real(c_double) :: btmp1_(3)
      
              do ctmp1_ = 1, 3_c_int
                call closure1_(ctmp1_, btmp1_(ctmp1_))
      
              end do
      
      
              x__copy_ = btmp1_
              x__local_ => x__copy_
            end block
            if (.not. allocated(x__copy_)) x__local_ => x
            if (.not. allocated(x__copy_)) x__local_ => x
            second = (sum(x__local_) + size(x__local_))
            block
              real(c_double) :: btmp1_(2)
      
              call pair(btmp1_)
              if (quickr_err_msg(1) /= c_null_char) return
              x__copy_ = btmp1_
              x__local_ => x__copy_
            end block
            if (.not. allocated(x__copy_)) x__local_ => x
            res = [ first, second, sum(x__local_) ]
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
        const int* const flag__,
        double* const out___,
        char* quickr_err_msg);
      
      SEXP fn_(SEXP _args) {
        // flag
        _args = CDR(_args);
        SEXP flag = CAR(_args);
        if (TYPEOF(flag) != LGLSXP) {
          Rf_error("typeof(flag) must be 'logical', not '%s'", Rf_type2char(TYPEOF(flag)));
        }
        const int* const flag__ = LOGICAL(flag);
        const R_xlen_t flag__len_ = Rf_xlength(flag);
        
        if (flag__len_ != 1)
          Rf_error("length(flag) must be 1, not %0.f",
                    (double)flag__len_);
        const R_xlen_t out___len_ = 3;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(flag__, out___, quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        UNPROTECT(1);
        return out_;
      }

# a singleton callback can resize a local with a stable host

    Code
      fn
    Output
      function(flag) {
          declare(type(flag = logical(1)), type(x = double(NA)))
          x <- c(1, 2, 3)
          edit <- function() {
            if (flag) {
              x <- sapply(seq_len(1L), function(i) as.double(i))
            }
            sum(x) + length(x)
          }
          edit()
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(flag, out_) bind(c)
        use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! args
        integer(c_int), intent(in) :: flag ! logical
        real(c_double), intent(out) :: out_
      
        ! locals
        real(c_double), allocatable :: x(:)
      
        ! targets
        target :: x
        ! manifest end
      
      
        x = [ 1.0_c_double, 2.0_c_double, 3.0_c_double ]
      
        call edit(out_)
      
        contains
          subroutine closure1_(i, res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            integer(c_int), intent(in) :: i
            real(c_double), intent(out) :: res
      
      
            res = real(i, kind=c_double)
          end subroutine
          subroutine edit(res)
            use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(out) :: res
            real(c_double), pointer, contiguous :: x__local_(:)
            real(c_double), target, allocatable :: x__copy_(:)
            integer(c_int) :: ctmp1_
      
            if ((flag/=0)) then
              block
                real(c_double), allocatable :: btmp1_(:)
      
                allocate(btmp1_((0 + 1)))
                do ctmp1_ = 1, 1_c_int
                  call closure1_(ctmp1_, btmp1_(ctmp1_))
      
                end do
      
      
                x__copy_ = btmp1_
                x__local_ => x__copy_
              end block
            end if
            if (.not. allocated(x__copy_)) x__local_ => x
            if (.not. allocated(x__copy_)) x__local_ => x
            res = (sum(x__local_) + size(x__local_))
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(const int* const flag__, double* const out___);
      
      SEXP fn_(SEXP _args) {
        // flag
        _args = CDR(_args);
        SEXP flag = CAR(_args);
        if (TYPEOF(flag) != LGLSXP) {
          Rf_error("typeof(flag) must be 'logical', not '%s'", Rf_type2char(TYPEOF(flag)));
        }
        const int* const flag__ = LOGICAL(flag);
        const R_xlen_t flag__len_ = Rf_xlength(flag);
        
        if (flag__len_ != 1)
          Rf_error("length(flag) must be 1, not %0.f",
                    (double)flag__len_);
        const R_xlen_t out___len_ = (1);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(flag__, out___);
        
        UNPROTECT(1);
        return out_;
      }

# a call reads its argument before the destination becomes local

    Code
      fn
    Output
      function(x, flag) {
          declare(type(x = double(1)), type(flag = logical(1)))
          change <- function(value) {
            x <<- 5
            value
          }
          edit <- function() {
            if (flag) {
              x <- change(x)
            }
            x <<- 9
            x
          }
          edit()
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, flag, out_) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(in out) :: x
        integer(c_int), intent(in) :: flag ! logical
        real(c_double), intent(out) :: out_
      
        ! targets
        target :: x
        ! manifest end
      
      
      
      
        call edit(out_)
      
        contains
          subroutine change(value, res)
            use iso_c_binding, only: c_double
            implicit none
      
            real(c_double), target :: value
            real(c_double), intent(out) :: res
      
            x = 5.0_c_double
            res = value
          end subroutine
          subroutine edit(res)
            use iso_c_binding, only: c_double
            implicit none
      
            real(c_double), intent(out) :: res
            real(c_double), pointer :: x__local_
            real(c_double), target :: x__copy_
      
            x__local_ => x
            if ((flag/=0)) then
              block
                real(c_double) :: btmp1_
      
                call change(x__local_, btmp1_)
      
                x__copy_ = btmp1_
                x__local_ => x__copy_
              end block
            end if
            x = 9.0_c_double
            res = x__local_
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(
        double* const x__,
        const int* const flag__,
        double* const out___);
      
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
        
        // flag
        _args = CDR(_args);
        SEXP flag = CAR(_args);
        if (TYPEOF(flag) != LGLSXP) {
          Rf_error("typeof(flag) must be 'logical', not '%s'", Rf_type2char(TYPEOF(flag)));
        }
        const int* const flag__ = LOGICAL(flag);
        const R_xlen_t flag__len_ = Rf_xlength(flag);
        
        if (x__len_ != 1)
          Rf_error("length(x) must be 1, not %0.f",
                    (double)x__len_);
        if (flag__len_ != 1)
          Rf_error("length(flag) must be 1, not %0.f",
                    (double)flag__len_);
        const R_xlen_t out___len_ = (1);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(x__, flag__, out___);
        
        UNPROTECT(1);
        return out_;
      }

# calls size their output from the current local after a resize

    Code
      fn
    Output
      function(flag) {
          declare(type(flag = logical(1)), type(x = double(NA)))
          x <- c(1, 2, 3)
          inc <- function(v) v + 1
          edit <- function() {
            x <<- c(6, 7, 8, 9)
            if (flag) {
              x[1L] <- 1
            }
            x <<- c(10, 20)
            x <- inc(x)
            x <- (inc(x))
            sum(x) + length(x)
          }
          edit()
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(flag, out_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_int, c_null_char, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        integer(c_int), intent(in) :: flag ! logical
        real(c_double), intent(out) :: out_
      
        ! locals
        real(c_double), allocatable :: x(:)
      
        ! targets
        target :: x
        ! manifest end
      
      
        x = [ 1.0_c_double, 2.0_c_double, 3.0_c_double ]
      
      
        call edit(out_)
        if (quickr_err_msg(1) /= c_null_char) return
      
        contains
          subroutine inc(v, res)
            use iso_c_binding, only: c_double, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(in) :: v(:)
            real(c_double), intent(out) :: res(:)
      
      
            if (size((v + 1.0_c_double), 1, kind=c_ptrdiff_t) /= size(res, 1, kind=c_ptrdiff_t)) then
              call quickr_set_error_msg("closure result shape does not match output shape")
              return
            end if
            res = (v + 1.0_c_double)
          end subroutine
          subroutine edit(res)
            use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(out) :: res
            real(c_double), pointer, contiguous :: x__local_(:)
            real(c_double), target, allocatable :: x__copy_(:)
      
            x = [ 6.0_c_double, 7.0_c_double, 8.0_c_double, 9.0_c_double ]
            if ((flag/=0)) then
              block
                real(c_double) :: btmp1_
      
                btmp1_ = 1.0_c_double
                if (.not. allocated(x__copy_)) x__local_ => x
                if (.not. allocated(x__copy_)) then
                  x__copy_ = x
                  x__local_ => x__copy_
                end if
                x__local_(1_c_int) = btmp1_
              end block
            end if
            x = [ 10.0_c_double, 20.0_c_double ]
            block
              real(c_double), allocatable :: btmp1_(:)
      
              if (.not. allocated(x__copy_)) x__local_ => x
              allocate(btmp1_(size(x__local_, 1, kind=c_ptrdiff_t)))
              call inc(x__local_, btmp1_)
              if (quickr_err_msg(1) /= c_null_char) return
              x__copy_ = btmp1_
              x__local_ => x__copy_
            end block
            block
              real(c_double), allocatable :: btmp1_(:)
      
              if (.not. allocated(x__copy_)) x__local_ => x
              allocate(btmp1_(size(x__local_, 1, kind=c_ptrdiff_t)))
              call inc(x__local_, btmp1_)
              if (quickr_err_msg(1) /= c_null_char) return
              x__copy_ = (btmp1_)
              x__local_ => x__copy_
            end block
            if (.not. allocated(x__copy_)) x__local_ => x
            if (.not. allocated(x__copy_)) x__local_ => x
            res = (sum(x__local_) + size(x__local_))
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
        const int* const flag__,
        double* const out___,
        char* quickr_err_msg);
      
      SEXP fn_(SEXP _args) {
        // flag
        _args = CDR(_args);
        SEXP flag = CAR(_args);
        if (TYPEOF(flag) != LGLSXP) {
          Rf_error("typeof(flag) must be 'logical', not '%s'", Rf_type2char(TYPEOF(flag)));
        }
        const int* const flag__ = LOGICAL(flag);
        const R_xlen_t flag__len_ = Rf_xlength(flag);
        
        if (flag__len_ != 1)
          Rf_error("length(flag) must be 1, not %0.f",
                    (double)flag__len_);
        const R_xlen_t out___len_ = (1);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(flag__, out___, quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        UNPROTECT(1);
        return out_;
      }

# constructors use the current length of a conditional capture

    Code
      fn
    Output
      function(flag) {
          declare(type(flag = logical(1)), type(x = double(NA)))
          x <- c(1, 2, 3)
          change <- function(value) {
            x[2L] <<- 9
            value
          }
          edit <- function() {
            if (flag) {
              x[1L] <- 1
            }
            x <<- c(10, 20)
            saved <- double(length(x))
            diagonal <- diag(length(x))
            mapped <- sapply(x, change)
            c(
              length(saved),
              length(double(length(x))),
              nrow(diagonal),
              length(mapped),
              sum(mapped)
            )
          }
          edit()
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(flag, out_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_int, c_null_char, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        integer(c_int), intent(in) :: flag ! logical
        real(c_double), intent(out) :: out_(5)
      
        ! locals
        real(c_double), allocatable :: x(:)
      
        ! targets
        target :: x
        ! manifest end
      
      
        x = [ 1.0_c_double, 2.0_c_double, 3.0_c_double ]
      
      
        call edit(out_)
        if (quickr_err_msg(1) /= c_null_char) return
      
        contains
          subroutine change(value, res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(in) :: value
            real(c_double), intent(out) :: res
      
            x(2_c_int) = 9.0_c_double
            res = value
          end subroutine
          subroutine edit(res)
            use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(out) :: res(:)
            real(c_double), pointer, contiguous :: x__local_(:)
            real(c_double), target, allocatable :: x__copy_(:)
            real(c_double), allocatable :: saved(:)
            real(c_double), allocatable :: diagonal(:, :)
            integer(c_int) :: ctmp1_
            real(c_double), allocatable :: mapped(:)
      
            if ((flag/=0)) then
              block
                real(c_double) :: btmp1_
      
                btmp1_ = 1.0_c_double
                if (.not. allocated(x__copy_)) x__local_ => x
                if (.not. allocated(x__copy_)) then
                  x__copy_ = x
                  x__local_ => x__copy_
                end if
                x__local_(1_c_int) = btmp1_
              end block
            end if
            x = [ 10.0_c_double, 20.0_c_double ]
            if (.not. allocated(x__copy_)) x__local_ => x
            if (size(x__local_, 1, kind=c_ptrdiff_t) < 0) then
              call quickr_set_error_msg("invalid 'length' argument")
              return
            end if
            if (allocated(saved)) then
              if (size(saved, 1, kind=c_ptrdiff_t) /= (size(x__local_, 1, kind=c_ptrdiff_t))) deallocate(saved)
            end if
            if (.not. allocated(saved)) allocate(saved(size(x__local_, 1, kind=c_ptrdiff_t)))
            saved = 0.0_c_double
            block
              real(c_double) :: btmp1_
              integer(c_int) :: btmp2_
      
              if (.not. allocated(x__copy_)) x__local_ => x
              btmp1_ = 1.0_c_double
              if (allocated(diagonal)) then
          if (size(diagonal, 1, kind=c_ptrdiff_t) /= (size(x__local_, 1, kind=c_ptrdiff_t)) .or. size(diagonal, 2, kind=c_ptrdiff_t) /=&
          & (size(x__local_, 1, kind=c_ptrdiff_t))) deallocate(diagonal)
              end if
      if (.not. allocated(diagonal)) allocate(diagonal(size(x__local_, 1, kind=c_ptrdiff_t), size(x__local_, 1, kind=c_ptrdiff_t)))
              diagonal = 0.0_c_double
              do btmp2_ = 1_c_int, int(size(x__local_, 1, kind=c_ptrdiff_t), kind=c_int)
                diagonal(btmp2_, btmp2_) = btmp1_
              end do
            end block
            block
              real(c_double), allocatable :: btmp1_(:)
      
              if (.not. allocated(x__copy_)) x__local_ => x
              if (allocated(mapped)) then
                if (size(mapped, 1, kind=c_ptrdiff_t) /= (size(x__local_, 1, kind=c_ptrdiff_t))) deallocate(mapped)
              end if
              if (.not. allocated(mapped)) allocate(mapped(size(x__local_, 1, kind=c_ptrdiff_t)))
              btmp1_ = x__local_
              do ctmp1_ = 1_c_int, size(btmp1_)
                call change(btmp1_(ctmp1_), mapped(ctmp1_))
      
              end do
      
            end block
            block
              real(c_double), allocatable :: btmp1_(:)
      
              if (.not. allocated(x__copy_)) x__local_ => x
              if (size(x__local_, 1, kind=c_ptrdiff_t) < 0) then
                call quickr_set_error_msg("invalid 'length' argument")
                return
              end if
              allocate(btmp1_(size(x__local_, 1, kind=c_ptrdiff_t)))
              btmp1_ = 0.0_c_double
          res = [ real(size(saved), kind=c_double), real(size(btmp1_), kind=c_double), real(size(diagonal, 1), kind=c_double),&
          & real(size(mapped), kind=c_double), sum(mapped) ]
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
        const int* const flag__,
        double* const out___,
        char* quickr_err_msg);
      
      SEXP fn_(SEXP _args) {
        // flag
        _args = CDR(_args);
        SEXP flag = CAR(_args);
        if (TYPEOF(flag) != LGLSXP) {
          Rf_error("typeof(flag) must be 'logical', not '%s'", Rf_type2char(TYPEOF(flag)));
        }
        const int* const flag__ = LOGICAL(flag);
        const R_xlen_t flag__len_ = Rf_xlength(flag);
        
        if (flag__len_ != 1)
          Rf_error("length(flag) must be 1, not %0.f",
                    (double)flag__len_);
        const R_xlen_t out___len_ = 5;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(flag__, out___, quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        UNPROTECT(1);
        return out_;
      }

# a constructor reads the current scalar capture

    Code
      fn
    Output
      function(k, flag) {
          declare(type(k = integer(1)), type(flag = logical(1)))
          edit <- function() {
            if (flag) {
              k <- 3L
            }
            k <<- 9L
            y <- integer(k)
            length(y)
          }
          edit()
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(k, flag, out_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_int, c_null_char
        implicit none
      
        ! manifest start
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        integer(c_int), intent(in out) :: k
        integer(c_int), intent(in) :: flag ! logical
        integer(c_int), intent(out) :: out_
      
        ! targets
        target :: k
        ! manifest end
      
      
      
        call edit(out_)
        if (quickr_err_msg(1) /= c_null_char) return
      
        contains
          subroutine edit(res)
            use iso_c_binding, only: c_int, c_ptrdiff_t
            implicit none
      
            integer(c_int), intent(out) :: res
            integer(c_int), pointer :: k__local_
            integer(c_int), target :: k__copy_
            integer(c_int), allocatable :: y(:)
      
            k__local_ => k
            if ((flag/=0)) then
              k__copy_ = 3_c_int
              k__local_ => k__copy_
            end if
            k = 9_c_int
            if (k__local_ < 0) then
              call quickr_set_error_msg("invalid 'length' argument")
              return
            end if
            if (allocated(y)) then
              if (size(y, 1, kind=c_ptrdiff_t) /= (k__local_)) deallocate(y)
            end if
            if (.not. allocated(y)) allocate(y(k__local_))
            y = 0_c_int
            res = size(y)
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
        int* const k__,
        const int* const flag__,
        int* const out___,
        char* quickr_err_msg);
      
      SEXP fn_(SEXP _args) {
        // k
        _args = CDR(_args);
        SEXP k = CAR(_args);
        if (TYPEOF(k) != INTSXP) {
          Rf_error("typeof(k) must be 'integer', not '%s'", Rf_type2char(TYPEOF(k)));
        }
        k = Rf_duplicate(k);
        SETCAR(_args, k);
        int* const k__ = INTEGER(k);
        const R_xlen_t k__len_ = Rf_xlength(k);
        
        // flag
        _args = CDR(_args);
        SEXP flag = CAR(_args);
        if (TYPEOF(flag) != LGLSXP) {
          Rf_error("typeof(flag) must be 'logical', not '%s'", Rf_type2char(TYPEOF(flag)));
        }
        const int* const flag__ = LOGICAL(flag);
        const R_xlen_t flag__len_ = Rf_xlength(flag);
        
        if (k__len_ != 1)
          Rf_error("length(k) must be 1, not %0.f",
                    (double)k__len_);
        if (flag__len_ != 1)
          Rf_error("length(flag) must be 1, not %0.f",
                    (double)flag__len_);
        const R_xlen_t out___len_ = (1);
        SEXP out_ = PROTECT(Rf_allocVector(INTSXP, out___len_));
        int* out___ = INTEGER(out_);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(
          k__,
          flag__,
          out___,
          quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        UNPROTECT(1);
        return out_;
      }

# a result uses the scalar argument before a later local shadows it

    Code
      fn
    Output
      function(k) {
          declare(type(k = integer(1)))
          make <- function(n) {
            y <- integer(n)
            n <- n + 1L
            y
          }
          first <- make(k)
          c(length(first), length(make(k + 1L)), length(make(1L)))
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(k, out_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_int, c_null_char
        implicit none
      
        ! manifest start
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        integer(c_int), intent(in) :: k
        integer(c_int), intent(out) :: out_(3)
      
        ! locals
        integer(c_int), allocatable :: first(:)
        ! manifest end
      
        allocate(first(k))
      
      
      
        call make(k, first)
        if (quickr_err_msg(1) /= c_null_char) return
        block
          integer(c_int), allocatable :: btmp1_(:)
          integer(c_int), allocatable :: btmp2_(:)
      
          allocate(btmp1_((k + 1)))
          call make((k + 1_c_int), btmp1_)
          if (quickr_err_msg(1) /= c_null_char) return
          allocate(btmp2_((0 + 1)))
          call make(1_c_int, btmp2_)
          if (quickr_err_msg(1) /= c_null_char) return
          out_ = [ size(first), size(btmp1_), size(btmp2_) ]
        end block
      
        contains
          subroutine make(n, res)
            use iso_c_binding, only: c_int, c_ptrdiff_t
            implicit none
      
            integer(c_int), intent(in) :: n
            integer(c_int), intent(out) :: res(:)
            integer(c_int) :: y(n)
            integer(c_int) :: n__local_
      
            if (n < 0) then
              call quickr_set_error_msg("invalid 'length' argument")
              return
            end if
            y = 0_c_int
            n__local_ = (n + 1_c_int)
            if (size(y, 1, kind=c_ptrdiff_t) /= size(res, 1, kind=c_ptrdiff_t)) then
              call quickr_set_error_msg("closure result shape does not match output shape")
              return
            end if
            res = y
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
        const int* const k__,
        int* const out___,
        char* quickr_err_msg);
      
      SEXP fn_(SEXP _args) {
        // k
        _args = CDR(_args);
        SEXP k = CAR(_args);
        if (TYPEOF(k) != INTSXP) {
          Rf_error("typeof(k) must be 'integer', not '%s'", Rf_type2char(TYPEOF(k)));
        }
        const int* const k__ = INTEGER(k);
        const R_xlen_t k__len_ = Rf_xlength(k);
        
        if (k__len_ != 1)
          Rf_error("length(k) must be 1, not %0.f",
                    (double)k__len_);
        const R_xlen_t out___len_ = 3;
        SEXP out_ = PROTECT(Rf_allocVector(INTSXP, out___len_));
        int* out___ = INTEGER(out_);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(k__, out___, quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        UNPROTECT(1);
        return out_;
      }

# a fill can allocate after an earlier assignment was skipped

    Code
      fn
    Output
      function(flag) {
          declare(type(flag = logical(1)), type(x = double(NA)))
          x <- c(1, 2, 3)
          edit <- function() {
            if (flag) {
              x[1L] <- 1
            }
            if (flag) {
              y <- double(length(x))
            }
            y <- double(length(x))
            sum(y)
          }
          edit()
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(flag, out_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_int, c_null_char, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        integer(c_int), intent(in) :: flag ! logical
        real(c_double), intent(out) :: out_
      
        ! locals
        real(c_double), allocatable :: x(:)
      
        ! targets
        target :: x
        ! manifest end
      
      
        x = [ 1.0_c_double, 2.0_c_double, 3.0_c_double ]
      
        call edit(out_)
        if (quickr_err_msg(1) /= c_null_char) return
      
        contains
          subroutine edit(res)
            use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(out) :: res
            real(c_double), pointer, contiguous :: x__local_(:)
            real(c_double), target, allocatable :: x__copy_(:)
            real(c_double), allocatable :: y(:)
      
            if ((flag/=0)) then
              block
                real(c_double) :: btmp1_
      
                btmp1_ = 1.0_c_double
                if (.not. allocated(x__copy_)) x__local_ => x
                if (.not. allocated(x__copy_)) then
                  x__copy_ = x
                  x__local_ => x__copy_
                end if
                x__local_(1_c_int) = btmp1_
              end block
            end if
            if ((flag/=0)) then
              if (.not. allocated(x__copy_)) x__local_ => x
              if (size(x__local_, 1, kind=c_ptrdiff_t) < 0) then
                call quickr_set_error_msg("invalid 'length' argument")
                return
              end if
              if (allocated(y)) then
                if (size(y, 1, kind=c_ptrdiff_t) /= (size(x__local_, 1, kind=c_ptrdiff_t))) deallocate(y)
              end if
              if (.not. allocated(y)) allocate(y(size(x__local_, 1, kind=c_ptrdiff_t)))
              y = 0.0_c_double
            end if
            if (.not. allocated(x__copy_)) x__local_ => x
            if (size(x__local_, 1, kind=c_ptrdiff_t) < 0) then
              call quickr_set_error_msg("invalid 'length' argument")
              return
            end if
            if (allocated(y)) then
              if (size(y, 1, kind=c_ptrdiff_t) /= (size(x__local_, 1, kind=c_ptrdiff_t))) deallocate(y)
            end if
            if (.not. allocated(y)) allocate(y(size(x__local_, 1, kind=c_ptrdiff_t)))
            y = 0.0_c_double
            res = sum(y)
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
        const int* const flag__,
        double* const out___,
        char* quickr_err_msg);
      
      SEXP fn_(SEXP _args) {
        // flag
        _args = CDR(_args);
        SEXP flag = CAR(_args);
        if (TYPEOF(flag) != LGLSXP) {
          Rf_error("typeof(flag) must be 'logical', not '%s'", Rf_type2char(TYPEOF(flag)));
        }
        const int* const flag__ = LOGICAL(flag);
        const R_xlen_t flag__len_ = Rf_xlength(flag);
        
        if (flag__len_ != 1)
          Rf_error("length(flag) must be 1, not %0.f",
                    (double)flag__len_);
        const R_xlen_t out___len_ = (1);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(flag__, out___, quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        UNPROTECT(1);
        return out_;
      }

# each writer can initialize a local whose first assignment was skipped

    Code
      fn
    Output
      function(flag) {
          declare(type(flag = logical(1)), type(x = double(NA)))
          x <- c(1, 2, 3)
          pair <- function() c(10, 20)
          edit <- function() {
            if (flag) {
              x[1L] <- 4
              a <- b <- mapped <- double(length(x))
              diagonal <- diag(length(x))
            }
            a <- c(5, 6)
            b <- pair()
            mapped <- sapply(seq_len(4L), function(i) as.double(i))
            diagonal <- diag(2L)
            c(sum(a), sum(b), sum(mapped), sum(diagonal), sum(x))
          }
          edit()
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(flag, out_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_int, c_null_char, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        integer(c_int), intent(in) :: flag ! logical
        real(c_double), intent(out) :: out_(5)
      
        ! locals
        real(c_double), allocatable :: x(:)
      
        ! targets
        target :: x
        ! manifest end
      
      
        x = [ 1.0_c_double, 2.0_c_double, 3.0_c_double ]
      
      
        call edit(out_)
        if (quickr_err_msg(1) /= c_null_char) return
      
        contains
          subroutine pair(res)
            use iso_c_binding, only: c_double, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(out) :: res(:)
      
      
            if (2 /= size(res, 1, kind=c_ptrdiff_t)) then
              call quickr_set_error_msg("closure result shape does not match output shape")
              return
            end if
            res = [ 10.0_c_double, 20.0_c_double ]
          end subroutine
          subroutine closure1_(i, res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            integer(c_int), intent(in) :: i
            real(c_double), intent(out) :: res
      
      
            res = real(i, kind=c_double)
          end subroutine
          subroutine edit(res)
            use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(out) :: res(:)
            real(c_double), pointer, contiguous :: x__local_(:)
            real(c_double), target, allocatable :: x__copy_(:)
            real(c_double), allocatable :: mapped(:)
            real(c_double), allocatable :: b(:)
            real(c_double), allocatable :: a(:)
            real(c_double), allocatable :: diagonal(:, :)
            integer(c_int) :: ctmp1_
      
            if ((flag/=0)) then
              block
                real(c_double) :: btmp1_
      
                btmp1_ = 4.0_c_double
                if (.not. allocated(x__copy_)) x__local_ => x
                if (.not. allocated(x__copy_)) then
                  x__copy_ = x
                  x__local_ => x__copy_
                end if
                x__local_(1_c_int) = btmp1_
              end block
              if (.not. allocated(x__copy_)) x__local_ => x
              if (size(x__local_, 1, kind=c_ptrdiff_t) < 0) then
                call quickr_set_error_msg("invalid 'length' argument")
                return
              end if
              if (allocated(mapped)) then
                if (size(mapped, 1, kind=c_ptrdiff_t) /= (size(x__local_, 1, kind=c_ptrdiff_t))) deallocate(mapped)
              end if
              if (.not. allocated(mapped)) allocate(mapped(size(x__local_, 1, kind=c_ptrdiff_t)))
              mapped = 0.0_c_double
              b = mapped
              a = b
              block
                real(c_double) :: btmp1_
                integer(c_int) :: btmp2_
      
                if (.not. allocated(x__copy_)) x__local_ => x
                btmp1_ = 1.0_c_double
                if (allocated(diagonal)) then
          if (size(diagonal, 1, kind=c_ptrdiff_t) /= (size(x__local_, 1, kind=c_ptrdiff_t)) .or. size(diagonal, 2, kind=c_ptrdiff_t) /=&
          & (size(x__local_, 1, kind=c_ptrdiff_t))) deallocate(diagonal)
                end if
      if (.not. allocated(diagonal)) allocate(diagonal(size(x__local_, 1, kind=c_ptrdiff_t), size(x__local_, 1, kind=c_ptrdiff_t)))
                diagonal = 0.0_c_double
                do btmp2_ = 1_c_int, int(size(x__local_, 1, kind=c_ptrdiff_t), kind=c_int)
                  diagonal(btmp2_, btmp2_) = btmp1_
                end do
              end block
            end if
            a = [ 5.0_c_double, 6.0_c_double ]
            if (allocated(b)) then
              if (size(b, 1, kind=c_ptrdiff_t) /= (2)) deallocate(b)
            end if
            if (.not. allocated(b)) allocate(b(2))
            call pair(b)
            if (quickr_err_msg(1) /= c_null_char) return
            if (allocated(mapped)) then
              if (size(mapped, 1, kind=c_ptrdiff_t) /= (4)) deallocate(mapped)
            end if
            if (.not. allocated(mapped)) allocate(mapped(4))
            do ctmp1_ = 1, 4_c_int
              call closure1_(ctmp1_, mapped(ctmp1_))
      
            end do
      
      
            block
              real(c_double) :: btmp1_
              real(c_double) :: btmp2_(2, 2)
              integer(c_int) :: btmp3_
      
              btmp1_ = 1.0_c_double
              btmp2_ = 0.0_c_double
              do btmp3_ = 1_c_int, int(2, kind=c_int)
                btmp2_(btmp3_, btmp3_) = btmp1_
              end do
              diagonal = btmp2_
            end block
            if (.not. allocated(x__copy_)) x__local_ => x
            res = [ sum(a), sum(b), sum(mapped), sum(diagonal), sum(x__local_) ]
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
        const int* const flag__,
        double* const out___,
        char* quickr_err_msg);
      
      SEXP fn_(SEXP _args) {
        // flag
        _args = CDR(_args);
        SEXP flag = CAR(_args);
        if (TYPEOF(flag) != LGLSXP) {
          Rf_error("typeof(flag) must be 'logical', not '%s'", Rf_type2char(TYPEOF(flag)));
        }
        const int* const flag__ = LOGICAL(flag);
        const R_xlen_t flag__len_ = Rf_xlength(flag);
        
        if (flag__len_ != 1)
          Rf_error("length(flag) must be 1, not %0.f",
                    (double)flag__len_);
        const R_xlen_t out___len_ = 5;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(flag__, out___, quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        UNPROTECT(1);
        return out_;
      }

# calls can supply the first shape of a declared local

    Code
      fn
    Output
      function(flag) {
          declare(type(flag = logical(1)), type(y = double(NA)), type(z = double(NA)))
          pair <- function() c(10, 20)
          if (flag) {
            y <- z <- c(1, 2, 3)
          }
          y <- pair()
          z <- sapply(y, function(v) v + 1)
          indexed <- sapply(seq_along(y), function(i) y[i] + 1)
          c(sum(y), sum(z), sum(indexed))
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(flag, out_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_int, c_null_char, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        integer(c_int), intent(in) :: flag ! logical
        real(c_double), intent(out) :: out_(3)
      
        ! locals
        real(c_double), allocatable :: y(:)
        real(c_double), allocatable :: z(:)
        integer(c_int) :: tmp1_
        integer(c_int) :: tmp2_
        real(c_double), allocatable :: indexed(:)
        ! manifest end
      
      
      
        if ((flag/=0)) then
          z = [ 1.0_c_double, 2.0_c_double, 3.0_c_double ]
          y = z
        end if
        if (allocated(y)) then
          if (size(y, 1, kind=c_ptrdiff_t) /= (2)) deallocate(y)
        end if
        if (.not. allocated(y)) allocate(y(2))
        call pair(y)
        if (quickr_err_msg(1) /= c_null_char) return
        if (allocated(z)) then
          if (size(z, 1, kind=c_ptrdiff_t) /= (size(y, 1, kind=c_ptrdiff_t))) deallocate(z)
        end if
        if (.not. allocated(z)) allocate(z(size(y, 1, kind=c_ptrdiff_t)))
        do tmp1_ = 1_c_int, size(y)
          call closure1_(y(tmp1_), z(tmp1_))
      
        end do
      
      
        if (allocated(indexed)) then
          if (size(indexed, 1, kind=c_ptrdiff_t) /= (size(y, 1, kind=c_ptrdiff_t))) deallocate(indexed)
        end if
        if (.not. allocated(indexed)) allocate(indexed(size(y, 1, kind=c_ptrdiff_t)))
        do tmp2_ = 1, size(y)
          call closure2_(tmp2_, indexed(tmp2_))
      
        end do
      
      
        out_ = [ sum(y), sum(z), sum(indexed) ]
      
        contains
          subroutine pair(res)
            use iso_c_binding, only: c_double, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(out) :: res(:)
      
      
            if (2 /= size(res, 1, kind=c_ptrdiff_t)) then
              call quickr_set_error_msg("closure result shape does not match output shape")
              return
            end if
            res = [ 10.0_c_double, 20.0_c_double ]
          end subroutine
          subroutine closure1_(v, res)
            use iso_c_binding, only: c_double
            implicit none
      
            real(c_double), intent(in) :: v
            real(c_double), intent(out) :: res
      
      
            res = (v + 1.0_c_double)
          end subroutine
          subroutine closure2_(i, res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            integer(c_int), intent(in) :: i
            real(c_double), intent(out) :: res
      
      
            res = (y(i) + 1.0_c_double)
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
        const int* const flag__,
        double* const out___,
        char* quickr_err_msg);
      
      SEXP fn_(SEXP _args) {
        // flag
        _args = CDR(_args);
        SEXP flag = CAR(_args);
        if (TYPEOF(flag) != LGLSXP) {
          Rf_error("typeof(flag) must be 'logical', not '%s'", Rf_type2char(TYPEOF(flag)));
        }
        const int* const flag__ = LOGICAL(flag);
        const R_xlen_t flag__len_ = Rf_xlength(flag);
        
        if (flag__len_ != 1)
          Rf_error("length(flag) must be 1, not %0.f",
                    (double)flag__len_);
        const R_xlen_t out___len_ = 3;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(flag__, out___, quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        UNPROTECT(1);
        return out_;
      }

# a named call result keeps its size after a capture changes

    Code
      fn
    Output
      function(flag) {
          declare(type(flag = logical(1)), type(x = double(NA)))
          x <- c(1, 2, 3)
          inc <- function(v) v + 1
          edit <- function() {
            if (flag) {
              x[1L] <- 5
            }
            x <<- c(10, 20)
            first <- inc(x)
            second <- (inc(x))
            x <<- c(1, 2, 3, 4)
            c(sum(first), sum(second), length(double(length(first))))
          }
          edit()
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(flag, out_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_int, c_null_char, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        integer(c_int), intent(in) :: flag ! logical
        real(c_double), intent(out) :: out_(3)
      
        ! locals
        real(c_double), allocatable :: x(:)
      
        ! targets
        target :: x
        ! manifest end
      
      
        x = [ 1.0_c_double, 2.0_c_double, 3.0_c_double ]
      
      
        call edit(out_)
        if (quickr_err_msg(1) /= c_null_char) return
      
        contains
          subroutine inc(v, res)
            use iso_c_binding, only: c_double, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(in) :: v(:)
            real(c_double), intent(out) :: res(:)
      
      
            if (size((v + 1.0_c_double), 1, kind=c_ptrdiff_t) /= size(res, 1, kind=c_ptrdiff_t)) then
              call quickr_set_error_msg("closure result shape does not match output shape")
              return
            end if
            res = (v + 1.0_c_double)
          end subroutine
          subroutine edit(res)
            use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(out) :: res(:)
            real(c_double), pointer, contiguous :: x__local_(:)
            real(c_double), target, allocatable :: x__copy_(:)
            real(c_double), allocatable :: first(:)
            real(c_double), allocatable :: second(:)
      
            if ((flag/=0)) then
              block
                real(c_double) :: btmp1_
      
                btmp1_ = 5.0_c_double
                if (.not. allocated(x__copy_)) x__local_ => x
                if (.not. allocated(x__copy_)) then
                  x__copy_ = x
                  x__local_ => x__copy_
                end if
                x__local_(1_c_int) = btmp1_
              end block
            end if
            x = [ 10.0_c_double, 20.0_c_double ]
            if (.not. allocated(x__copy_)) x__local_ => x
            if (allocated(first)) then
              if (size(first, 1, kind=c_ptrdiff_t) /= (size(x__local_, 1, kind=c_ptrdiff_t))) deallocate(first)
            end if
            if (.not. allocated(first)) allocate(first(size(x__local_, 1, kind=c_ptrdiff_t)))
            call inc(x__local_, first)
            if (quickr_err_msg(1) /= c_null_char) return
            block
              real(c_double), allocatable :: btmp1_(:)
      
              if (.not. allocated(x__copy_)) x__local_ => x
              allocate(btmp1_(size(x__local_, 1, kind=c_ptrdiff_t)))
              call inc(x__local_, btmp1_)
              if (quickr_err_msg(1) /= c_null_char) return
              second = (btmp1_)
            end block
            x = [ 1.0_c_double, 2.0_c_double, 3.0_c_double, 4.0_c_double ]
            block
              real(c_double), allocatable :: btmp1_(:)
      
              if (size(first, 1, kind=c_ptrdiff_t) < 0) then
                call quickr_set_error_msg("invalid 'length' argument")
                return
              end if
              allocate(btmp1_(size(first, 1, kind=c_ptrdiff_t)))
              btmp1_ = 0.0_c_double
              res = [ sum(first), sum(second), real(size(btmp1_), kind=c_double) ]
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
        const int* const flag__,
        double* const out___,
        char* quickr_err_msg);
      
      SEXP fn_(SEXP _args) {
        // flag
        _args = CDR(_args);
        SEXP flag = CAR(_args);
        if (TYPEOF(flag) != LGLSXP) {
          Rf_error("typeof(flag) must be 'logical', not '%s'", Rf_type2char(TYPEOF(flag)));
        }
        const int* const flag__ = LOGICAL(flag);
        const R_xlen_t flag__len_ = Rf_xlength(flag);
        
        if (flag__len_ != 1)
          Rf_error("length(flag) must be 1, not %0.f",
                    (double)flag__len_);
        const R_xlen_t out___len_ = 3;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(flag__, out___, quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        UNPROTECT(1);
        return out_;
      }

