# ifelse promotes branches and shapes like test

    Code
      fn
    Output
      function(c, a) {
          declare(type(c = logical(n)), type(a = double(n)))
          ifelse(c, 1L, a)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(c, a, out_, c__len_) bind(c)
        use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_ptrdiff_t), intent(in), value :: c__len_
      
        ! args
        integer(c_int), intent(in) :: c(c__len_) ! logical
        real(c_double), intent(in) :: a(c__len_)
        real(c_double), intent(out) :: out_(c__len_)
        ! manifest end
      
      
        block
      
          out_ = merge(real(1_c_int, kind=c_double), a, (c/=0))
        end block
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(
        const int* const c__,
        const double* const a__,
        double* const out___,
        const R_xlen_t c__len_);
      
      SEXP fn_(SEXP _args) {
        // c
        _args = CDR(_args);
        SEXP c = CAR(_args);
        if (TYPEOF(c) != LGLSXP) {
          Rf_error("typeof(c) must be 'logical', not '%s'", Rf_type2char(TYPEOF(c)));
        }
        const int* const c__ = LOGICAL(c);
        const R_xlen_t c__len_ = Rf_xlength(c);
        
        // a
        _args = CDR(_args);
        SEXP a = CAR(_args);
        if (TYPEOF(a) != REALSXP) {
          Rf_error("typeof(a) must be 'double', not '%s'", Rf_type2char(TYPEOF(a)));
        }
        const double* const a__ = REAL(a);
        const R_xlen_t a__len_ = Rf_xlength(a);
        
        if (c__len_ != a__len_)
          Rf_error("length(a) must equal length(c),"
                   " but are %0.f and %0.f",
                    (double)a__len_, (double)c__len_);
        const R_xlen_t out___len_ = c__len_;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(
          c__,
          a__,
          out___,
          c__len_);
        
        UNPROTECT(1);
        return out_;
      }

# a nested pure selection stays inline without conflicting writes

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(n)))
          ifelse(x > 0, x, -x) + 1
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
      
      
        block
      
          out_ = (merge(x, (-x), (x > 0.0_c_double)) + 1.0_c_double)
        end block
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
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
        
        fn(x__, out___, x__len_);
        
        UNPROTECT(1);
        return out_;
      }

# ifelse guards unknown branch lengths at runtime

    Code
      fn
    Output
      function(c, a, b) {
          declare(type(c = logical(NA)), type(a = double(NA)), type(b = double(NA)))
          ifelse(c, a, b)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(c, a, b, out_, a__len_, b__len_, c__len_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_int, c_null_char, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_ptrdiff_t), intent(in), value :: c__len_
        integer(c_ptrdiff_t), intent(in), value :: a__len_
        integer(c_ptrdiff_t), intent(in), value :: b__len_
      
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        integer(c_int), intent(in) :: c(c__len_) ! logical
        real(c_double), intent(in) :: a(a__len_)
        real(c_double), intent(in) :: b(b__len_)
        real(c_double), intent(out) :: out_(c__len_)
        ! manifest end
      
      
        block
          logical, allocatable :: btmp1_(:) ! logical
          real(c_double), allocatable :: btmp2_(:)
      
          allocate(btmp1_(c__len_))
          btmp1_ = (c/=0)
          if (any(btmp1_)) then
            if (size(a, 1, kind=c_ptrdiff_t) /= size(btmp1_, 1, kind=c_ptrdiff_t)) then
      call quickr_set_error_msg("ifelse() `yes` and `no` must be scalars or match the shape of `test`; R-style recycling is not&
      & supported")
              return
            end if
            if (.not. allocated(btmp2_)) allocate(btmp2_(size(btmp1_, 1, kind=c_ptrdiff_t)))
            where (btmp1_) btmp2_ = a
          end if
          if (any(.not. btmp1_)) then
            if (size(b, 1, kind=c_ptrdiff_t) /= size(btmp1_, 1, kind=c_ptrdiff_t)) then
      call quickr_set_error_msg("ifelse() `yes` and `no` must be scalars or match the shape of `test`; R-style recycling is not&
      & supported")
              return
            end if
            if (.not. allocated(btmp2_)) allocate(btmp2_(size(btmp1_, 1, kind=c_ptrdiff_t)))
            where (.not. btmp1_) btmp2_ = b
          end if
          if (.not. allocated(btmp2_)) allocate(btmp2_(size(btmp1_, 1, kind=c_ptrdiff_t)))
          out_ = btmp2_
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
      
      
      extern void fn(
        const int* const c__,
        const double* const a__,
        const double* const b__,
        double* const out___,
        const R_xlen_t a__len_,
        const R_xlen_t b__len_,
        const R_xlen_t c__len_,
        char* quickr_err_msg);
      
      SEXP fn_(SEXP _args) {
        // c
        _args = CDR(_args);
        SEXP c = CAR(_args);
        if (TYPEOF(c) != LGLSXP) {
          Rf_error("typeof(c) must be 'logical', not '%s'", Rf_type2char(TYPEOF(c)));
        }
        const int* const c__ = LOGICAL(c);
        const R_xlen_t c__len_ = Rf_xlength(c);
        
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
        
        const R_xlen_t out___len_ = c__len_;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(
          c__,
          a__,
          b__,
          out___,
          a__len_,
          b__len_,
          c__len_,
          quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        UNPROTECT(1);
        return out_;
      }

# ifelse keeps the selector when a branch changes it

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(2)))
          mask <- x > 0
          change <- function() {
            mask[1L] <<- FALSE
            x + 4
          }
          ifelse(mask, change(), x)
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
        real(c_double), intent(in) :: x(2)
        real(c_double), intent(out) :: out_(2)
      
        ! locals
        logical :: mask(2) ! logical
        ! manifest end
      
      
        mask = (x > 0.0_c_double)
      
        block
          logical :: btmp2_(2) ! logical
          real(c_double) :: btmp3_(2)
      
          btmp2_ = mask
          if (any(btmp2_)) then
            block
              real(c_double) :: btmp1_(2)
      
              call change(btmp1_)
              where (btmp2_) btmp3_ = btmp1_
            end block
          end if
          if (any(.not. btmp2_)) then
            where (.not. btmp2_) btmp3_ = x
          end if
          out_ = btmp3_
        end block
      
        contains
          subroutine change(res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(out) :: res(:)
      
            mask(1_c_int) = .false.
            res = (x + 4.0_c_double)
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
        
        if (x__len_ != 2)
          Rf_error("length(x) must be 2, not %0.f",
                    (double)x__len_);
        const R_xlen_t out___len_ = 2;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(x__, out___);
        
        UNPROTECT(1);
        return out_;
      }

# ifelse uses the stored mask extent after a branch rebinds its size

    Code
      fn
    Output
      function(n, x) {
          declare(type(n = integer(1)), type(x = double(n)))
          mask <- x > 0
          change <- function() {
            n <<- n - 1L
            x + 4
          }
          ifelse(mask, change(), x)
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
        real(c_double), intent(out) :: out_(n)
      
        ! locals
        logical, allocatable :: mask(:) ! logical
        ! manifest end
      
        allocate(mask(n))
      
      
        mask = (x > 0.0_c_double)
      
        block
          real(c_double), allocatable :: btmp2_(:)
      
          if (any(mask)) then
            block
              real(c_double), allocatable :: btmp1_(:)
      
              allocate(btmp1_(size(x, 1, kind=c_ptrdiff_t)))
              call change(btmp1_)
              if (quickr_err_msg(1) /= c_null_char) return
              if (size(btmp1_, 1, kind=c_ptrdiff_t) /= size(mask, 1, kind=c_ptrdiff_t)) then
      call quickr_set_error_msg("ifelse() `yes` and `no` must be scalars or match the shape of `test`; R-style recycling is not&
      & supported")
                return
              end if
              if (.not. allocated(btmp2_)) allocate(btmp2_(size(mask, 1, kind=c_ptrdiff_t)))
              where (mask) btmp2_ = btmp1_
            end block
          end if
          if (any(.not. mask)) then
            if (.not. allocated(btmp2_)) allocate(btmp2_(size(mask, 1, kind=c_ptrdiff_t)))
            where (.not. mask) btmp2_ = x
          end if
          if (.not. allocated(btmp2_)) allocate(btmp2_(size(mask, 1, kind=c_ptrdiff_t)))
          out_ = btmp2_
        end block
      
        contains
          subroutine change(res)
            use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
            implicit none
      
            real(c_double), intent(out) :: res(:)
      
            n = (n - 1_c_int)
            if (size((x + 4.0_c_double), 1, kind=c_ptrdiff_t) /= size(res, 1, kind=c_ptrdiff_t)) then
              call quickr_set_error_msg("closure result shape does not match output shape")
              return
            end if
            res = (x + 4.0_c_double)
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
        const R_xlen_t out___len_ = _as_int_n;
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

# ifelse keeps the selector length across an earlier reassignment

    Code
      fn
    Output
      function(n, x) {
          declare(type(n = integer(1)), type(x = double(n)))
          mask <- x > 0
          n <- n - 1L
          yes <- function() 4
          ifelse(mask, yes(), x)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(n, x, out_) bind(c)
        use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! args
        integer(c_int), intent(in out) :: n
        real(c_double), intent(in) :: x(n)
        real(c_double), intent(out) :: out_(n)
      
        ! locals
        logical, allocatable :: mask(:) ! logical
        ! manifest end
      
        allocate(mask(n))
      
      
        mask = (x > 0.0_c_double)
        n = (n - 1_c_int)
      
        block
          real(c_double), allocatable :: btmp2_(:)
      
          if (any(mask)) then
            block
              real(c_double) :: btmp1_
      
              call yes(btmp1_)
              if (.not. allocated(btmp2_)) allocate(btmp2_(size(mask, 1, kind=c_ptrdiff_t)))
              where (mask) btmp2_ = btmp1_
            end block
          end if
          if (any(.not. mask)) then
            if (.not. allocated(btmp2_)) allocate(btmp2_(size(mask, 1, kind=c_ptrdiff_t)))
            where (.not. mask) btmp2_ = x
          end if
          if (.not. allocated(btmp2_)) allocate(btmp2_(size(mask, 1, kind=c_ptrdiff_t)))
          out_ = btmp2_
        end block
      
        contains
          subroutine yes(res)
            use iso_c_binding, only: c_double
            implicit none
      
            real(c_double), intent(out) :: res
      
      
            res = 4.0_c_double
          end subroutine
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
        const R_xlen_t out___len_ = _as_int_n;
        SEXP out_ = PROTECT(Rf_allocVector(REALSXP, out___len_));
        double* out___ = REAL(out_);
        
        fn(n__, x__, out___);
        
        UNPROTECT(1);
        return out_;
      }

