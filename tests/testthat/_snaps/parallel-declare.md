# a parallel array edit takes one copy outside the loop

    Code
      fn
    Output
      function(x, change) {
          declare(type(x = double(n)), type(change = logical(1)))
          edit <- function() {
            declare(parallel())
            for (i in seq_along(x)) {
              if (change) {
                x[i] <- x[i] + 1
              }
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
      subroutine fn(x, change, y, x__len_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_int, c_null_char, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_ptrdiff_t), intent(in), value :: x__len_
      
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        real(c_double), intent(in out) :: x(x__len_)
        integer(c_int), intent(in) :: change ! logical
        real(c_double), intent(out) :: y(x__len_)
      
        ! targets
        target :: x
        ! manifest end
      
      
      
        call edit(y)
        if (quickr_err_msg(1) /= c_null_char) return
      
        contains
          subroutine edit(res)
            use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(out) :: res(:)
            real(c_double), pointer, contiguous :: x__local_(:)
            real(c_double), target :: x__copy_(size(x, 1, kind=c_ptrdiff_t))
            integer(c_int) :: i
            logical :: ctmp1_ ! logical
      
            x__local_ => x
      
            ctmp1_ = associated(x__local_, x__copy_)
            if (.not. ctmp1_) then
              x__copy_ = x__local_
              x__local_ => x__copy_
            end if
            !$omp parallel do reduction(.or.: ctmp1_)
            do i = 1, size(x__local_)
              if ((change/=0)) then
                ctmp1_ = .true.
                x__local_(i) = (x__local_(i) + 1.0_c_double)
              end if
            end do
            !$omp end parallel do
            if (.not. ctmp1_) x__local_ => x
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
            !$omp critical (quickr_error)
            if (quickr_err_msg(1) == c_null_char) then
              n = min(len(msg), 256 - 1)
              quickr_err_msg(1:n) = [(msg(i:i), i = 1, n)]
              quickr_err_msg(n + 1) = c_null_char
            end if
            !$omp end critical (quickr_error)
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
        const int* const change__,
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
        
        // change
        _args = CDR(_args);
        SEXP change = CAR(_args);
        if (TYPEOF(change) != LGLSXP) {
          Rf_error("typeof(change) must be 'logical', not '%s'", Rf_type2char(TYPEOF(change)));
        }
        const int* const change__ = LOGICAL(change);
        const R_xlen_t change__len_ = Rf_xlength(change);
        
        if (change__len_ != 1)
          Rf_error("length(change) must be 1, not %0.f",
                    (double)change__len_);
        const R_xlen_t y__len_ = x__len_;
        SEXP y = PROTECT(Rf_allocVector(REALSXP, y__len_));
        double* y__ = REAL(y);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(
          x__,
          change__,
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

# a parallel loop keeps private storage only after a local write

    Code
      fn
    Output
      function(flag) {
          declare(type(flag = logical(1)), type(x = double(NA)))
          x <- c(1, 2, 3)
          edit <- function() {
            x <<- c(6, 7, 8, 9)
            declare(parallel())
            for (i in seq_along(x)) {
              if (flag) x[i] <- x[i] + 1
            }
            x <<- c(10, 20)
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
          subroutine edit(res)
            use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(out) :: res
            real(c_double), pointer, contiguous :: x__local_(:)
            real(c_double), target, allocatable :: x__copy_(:)
            integer(c_int) :: i
            logical :: ctmp1_ ! logical
      
            x = [ 6.0_c_double, 7.0_c_double, 8.0_c_double, 9.0_c_double ]
      
            if (.not. allocated(x__copy_)) x__local_ => x
            ctmp1_ = allocated(x__copy_)
            if (.not. ctmp1_) then
              x__copy_ = x
              x__local_ => x__copy_
            end if
            !$omp parallel do reduction(.or.: ctmp1_)
            do i = 1, size(x__local_)
              if ((flag/=0)) then
                ctmp1_ = .true.
                x__local_(i) = (x__local_(i) + 1.0_c_double)
              end if
            end do
            !$omp end parallel do
            if (.not. ctmp1_) deallocate(x__copy_)
            x = [ 10.0_c_double, 20.0_c_double ]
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

# parallel reads see same-iteration host writes until a local edit

    Code
      fn
    Output
      function(local) {
          declare(type(local = logical(1)), type(x = double(NA)))
          x <- c(1, 2, 3)
          y <- double(3)
          edit <- function() {
            if (local) {
              x[1L] <- 4
            }
            declare(parallel())
            for (i in seq_len(3L)) {
              x[i] <<- 9
              y[i] <<- x[i]
            }
            for (j in seq_len(2L)) {
              x[1L] <- x[1L] + 1
            }
            sum(y)
          }
          edit()
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(local, out_) bind(c)
        use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! args
        integer(c_int), intent(in) :: local ! logical
        real(c_double), intent(out) :: out_
      
        ! locals
        real(c_double), allocatable :: x(:)
        real(c_double) :: y(3)
      
        ! targets
        target :: x
        ! manifest end
      
      
        x = [ 1.0_c_double, 2.0_c_double, 3.0_c_double ]
        y = 0.0_c_double
      
        call edit(out_)
      
        contains
          subroutine edit(res)
            use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(out) :: res
            real(c_double), pointer, contiguous :: x__local_(:)
            real(c_double), target, allocatable :: x__copy_(:)
            integer(c_int) :: i
            integer(c_int) :: j
            integer(c_int) :: ctmp1_
      
            if ((local/=0)) then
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
            end if
      
            if (.not. allocated(x__copy_)) x__local_ => x
            !$omp parallel do
            do i = 1, 3_c_int
              x(i) = 9.0_c_double
              y(i) = x__local_(i)
            end do
            !$omp end parallel do
            do ctmp1_ = 1, 2_c_int
              j = ctmp1_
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
            end do
            res = sum(y)
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(const int* const local__, double* const out___);
      
      SEXP fn_(SEXP _args) {
        // local
        _args = CDR(_args);
        SEXP local = CAR(_args);
        if (TYPEOF(local) != LGLSXP) {
          Rf_error("typeof(local) must be 'logical', not '%s'", Rf_type2char(TYPEOF(local)));
        }
        const int* const local__ = LOGICAL(local);
        const R_xlen_t local__len_ = Rf_xlength(local);
        
        if (local__len_ != 1)
          Rf_error("length(local) must be 1, not %0.f",
                    (double)local__len_);
        const R_xlen_t out___len_ = (1);
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(local__, out___);
        
        UNPROTECT(1);
        return out_;
      }

# a parallel local edit sees a preceding write to the same host

    Code
      fn
    Output
      function(x, flag) {
          declare(type(x = double(3)), type(flag = logical(1)))
          edit <- function() {
            declare(parallel())
            for (i in seq_len(1L)) {
              x[1L] <<- 9
              if (flag) x[1L] <- x[1L] + 1
            }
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
        real(c_double), intent(in out) :: x(3)
        integer(c_int), intent(in) :: flag ! logical
        real(c_double), intent(out) :: out_(3)
      
        ! targets
        target :: x
        ! manifest end
      
      
      
        call edit(out_)
      
        contains
          subroutine edit(res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(out) :: res(:)
            real(c_double), pointer, contiguous :: x__local_(:)
            real(c_double), target :: x__copy_(3)
            integer(c_int) :: i
      
            x__local_ => x
      
            !$omp parallel do
            do i = 1, 1_c_int
              x(1_c_int) = 9.0_c_double
              if ((flag/=0)) then
                if (.not. associated(x__local_, x__copy_)) then
                  x__copy_ = x__local_
                  x__local_ => x__copy_
                end if
                x__local_(1_c_int) = (x__local_(1_c_int) + 1.0_c_double)
              end if
            end do
            !$omp end parallel do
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

# parallel sapply needs no error handling for matching slices

    Code
      fn
    Output
      function(x, y) {
          declare(type(x = double(6)), type(y = double(6)))
          declare(parallel())
          out <- sapply(seq_len(3L), function(i) {
            lo <- 2L * i - 1L
            hi <- 2L * i
            sum((x[lo:hi] - y[lo:hi])^2)
          })
          out
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, y, out) bind(c)
        use iso_c_binding, only: c_double, c_int
        implicit none
      
        ! manifest start
        ! args
        real(c_double), intent(in) :: x(6)
        real(c_double), intent(in) :: y(6)
        real(c_double), intent(out) :: out(3)
      
        ! locals
        integer(c_int) :: tmp1_
        ! manifest end
      
      
      
        !$omp parallel do
        do tmp1_ = 1, 3_c_int
          call closure1_(tmp1_, out(tmp1_))
      
        end do
        !$omp end parallel do
      
        contains
          subroutine closure1_(i, res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            integer(c_int), intent(in) :: i
            real(c_double), intent(out) :: res
            integer(c_int) :: lo
            integer(c_int) :: hi
      
            lo = ((2_c_int * i) - 1_c_int)
            hi = (2_c_int * i)
            block
              real(c_double) :: btmp1_
      
              btmp1_ = 2.0_c_double
              res = sum((((x(lo:hi:sign(1, hi-lo)) - y(lo:hi:sign(1, hi-lo)))) ** (btmp1_)))
            end block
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
        const double* const y__,
        double* const out__);
      
      SEXP fn_(SEXP _args) {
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
        
        if (x__len_ != 6)
          Rf_error("length(x) must be 6, not %0.f",
                    (double)x__len_);
        if (y__len_ != 6)
          Rf_error("length(y) must be 6, not %0.f",
                    (double)y__len_);
        const R_xlen_t out__len_ = 3;
        SEXP out = PROTECT(Rf_allocVector(REALSXP, out__len_));
        double* out__ = REAL(out);
        
        fn(x__, y__, out__);
        
        UNPROTECT(1);
        return out;
      }

# serial loop variables stay private inside parallel loops

    Code
      fn
    Output
      function(x) {
          declare(type(x = integer(NA)))
          out <- integer(length(x))
          declare(parallel())
          for (i in seq_along(x)) {
            for (j in 1L:3L) {
              out[i] <- out[i] + j
            }
            out[i] <- out[i] + j
          }
          out
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, out, x__len_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_int, c_null_char, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_ptrdiff_t), intent(in), value :: x__len_
      
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        integer(c_int), intent(in) :: x(x__len_)
        integer(c_int), intent(out) :: out(x__len_)
      
        ! locals
        integer(c_int) :: i
        integer(c_int) :: j
        integer(c_int) :: tmp1_
        ! manifest end
      
      
        if (x__len_ < 0) then
          call quickr_set_error_msg("invalid 'length' argument")
          return
        end if
        out = 0_c_int
      
        !$omp parallel do private(j)
        do i = 1, size(x)
          do tmp1_ = 1_c_int, 3_c_int, sign(1, 3_c_int-1_c_int)
            j = tmp1_
            out(i) = (out(i) + j)
          end do
          out(i) = (out(i) + j)
        end do
        !$omp end parallel do
        if (quickr_err_msg(1) /= c_null_char) return
      
        contains
          subroutine quickr_set_error_msg(msg)
            character(len=*), intent(in) :: msg
            integer :: i
            integer :: n
            !$omp critical (quickr_error)
            if (quickr_err_msg(1) == c_null_char) then
              n = min(len(msg), 256 - 1)
              quickr_err_msg(1:n) = [(msg(i:i), i = 1, n)]
              quickr_err_msg(n + 1) = c_null_char
            end if
            !$omp end critical (quickr_error)
          end subroutine quickr_set_error_msg
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(
        const int* const x__,
        int* const out__,
        const R_xlen_t x__len_,
        char* quickr_err_msg);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != INTSXP) {
          Rf_error("typeof(x) must be 'integer', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        const int* const x__ = INTEGER(x);
        const R_xlen_t x__len_ = Rf_xlength(x);
        
        const R_xlen_t out__len_ = x__len_;
        SEXP out = PROTECT(Rf_allocVector(INTSXP, out__len_));
        int* out__ = INTEGER(out);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(
          x__,
          out__,
          x__len_,
          quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        UNPROTECT(1);
        return out;
      }

