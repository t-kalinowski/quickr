# zero-argument local closures can return logical constants

    Code
      fn
    Output
      function(x) {
          declare(type(x = integer(1)))
          yes <- function() TRUE
          no <- function() FALSE
          positive <- yes()
          negative <- no()
          c(positive, negative, x > 0L)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, out_) bind(c)
        use iso_c_binding, only: c_int
        implicit none
      
        ! manifest start
        ! args
        integer(c_int), intent(in) :: x
        integer(c_int), intent(out) :: out_(3) ! logical
      
        ! locals
        logical :: positive ! logical
        logical :: negative ! logical
        ! manifest end
      
      
      
      
        call yes(positive)
      
        call no(negative)
      
        out_ = [ positive, negative, (x > 0_c_int) ]
      
        contains
          subroutine yes(res)
            implicit none
      
            logical, intent(out) :: res ! logical
      
      
            res = .true.
          end subroutine
          subroutine no(res)
            implicit none
      
            logical, intent(out) :: res ! logical
      
      
            res = .false.
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(const int* const x__, int* const out___);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != INTSXP) {
          Rf_error("typeof(x) must be 'integer', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        const int* const x__ = INTEGER(x);
        const R_xlen_t x__len_ = Rf_xlength(x);
        
        if (x__len_ != 1)
          Rf_error("length(x) must be 1, not %0.f",
                    (double)x__len_);
        const R_xlen_t out___len_ = 3;
        SEXP out_ = PROTECT(Rf_allocVector(LGLSXP, out___len_));
        int* out___ = LOGICAL(out_);
        
        fn(x__, out___);
        
        UNPROTECT(1);
        return out_;
      }

# logical-only closures work in selected and skipped lazy branches

    Code
      fn
    Output
      function(flag) {
          declare(type(flag = logical(1)))
          yes <- function() TRUE
          no <- function() FALSE
          c(flag && yes(), flag && no(), flag || yes(), flag || no())
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(flag, out_) bind(c)
        use iso_c_binding, only: c_int
        implicit none
      
        ! manifest start
        ! args
        integer(c_int), intent(in) :: flag ! logical
        integer(c_int), intent(out) :: out_(4) ! logical
      
        ! locals
        logical :: tmp1_ ! logical
        logical :: tmp2_ ! logical
        logical :: tmp3_ ! logical
        logical :: tmp4_ ! logical
        ! manifest end
      
      
      
      
        tmp1_ = (flag/=0)
        if (tmp1_) then
          block
            logical :: btmp1_ ! logical
      
            call yes(btmp1_)
            tmp1_ = btmp1_
          end block
        end if
        tmp2_ = (flag/=0)
        if (tmp2_) then
          block
            logical :: btmp1_ ! logical
      
            call no(btmp1_)
            tmp2_ = btmp1_
          end block
        end if
        tmp3_ = (flag/=0)
        if (.not. tmp3_) then
          block
            logical :: btmp1_ ! logical
      
            call yes(btmp1_)
            tmp3_ = btmp1_
          end block
        end if
        tmp4_ = (flag/=0)
        if (.not. tmp4_) then
          block
            logical :: btmp1_ ! logical
      
            call no(btmp1_)
            tmp4_ = btmp1_
          end block
        end if
        out_ = [ tmp1_, tmp2_, tmp3_, tmp4_ ]
      
        contains
          subroutine yes(res)
            implicit none
      
            logical, intent(out) :: res ! logical
      
      
            res = .true.
          end subroutine
          subroutine no(res)
            implicit none
      
            logical, intent(out) :: res ! logical
      
      
            res = .false.
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(const int* const flag__, int* const out___);
      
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
        const R_xlen_t out___len_ = 4;
        SEXP out_ = PROTECT(Rf_allocVector(LGLSXP, out___len_));
        int* out___ = LOGICAL(out_);
        
        fn(flag__, out___);
        
        UNPROTECT(1);
        return out_;
      }

# inferring a logical callback emits each nested procedure once

    Code
      fn
    Output
      function(x) {
          declare(type(x = double(NA)))
          positive <- function(z) (function(value) value > 0)(z)
          out <- sapply(x, positive)
          out
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, out, x__len_) bind(c)
        use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_ptrdiff_t), intent(in), value :: x__len_
      
        ! args
        real(c_double), intent(in) :: x(x__len_)
        integer(c_int), intent(out) :: out(x__len_) ! logical
      
        ! locals
        integer(c_int) :: tmp1_
        ! manifest end
      
      
      
        do tmp1_ = 1_c_int, size(x)
          call positive(x(tmp1_), out(tmp1_))
      
        end do
      
      
        contains
          subroutine closure1_(value, res)
            use iso_c_binding, only: c_double
            implicit none
      
            real(c_double), intent(in) :: value
            logical, intent(out) :: res ! logical
      
      
            res = (value > 0.0_c_double)
          end subroutine
          subroutine positive(z, res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(in) :: z
            integer(c_int), intent(out) :: res ! logical
      
      
            block
              logical :: btmp1_ ! logical
      
              call closure1_(z, btmp1_)
              res = btmp1_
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
        int* const out__,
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
        
        const R_xlen_t out__len_ = x__len_;
        SEXP out = PROTECT(Rf_allocVector(LGLSXP, out__len_));
        int* out__ = LOGICAL(out);
        
        fn(x__, out__, x__len_);
        
        UNPROTECT(1);
        return out;
      }

# calls share a predicate across local and returned logical values

    Code
      fn
    Output
      function(x, y) {
          declare(type(x = double(1)), type(y = double(NA)))
          positive <- function(value) value > 0
          closure1. <- positive(x)
          opposite <- !closure1.
          flags <- sapply(y, positive)
          next_flag <- positive(x + 1)
          list(opposite = opposite, flags = flags, next_flag = next_flag)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, y, opposite, flags, next_flag, y__len_) bind(c)
        use iso_c_binding, only: c_double, c_int, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_ptrdiff_t), intent(in), value :: y__len_
      
        ! args
        real(c_double), intent(in) :: x
        real(c_double), intent(in) :: y(y__len_)
        integer(c_int), intent(out) :: opposite ! logical
        integer(c_int), intent(out) :: flags(y__len_) ! logical
        integer(c_int), intent(out) :: next_flag ! logical
      
        ! locals
        logical :: closure1_ ! logical
        integer(c_int) :: tmp1_
        ! manifest end
      
      
      
        call positive(x, closure1_)
      
        opposite = (.not. closure1_)
        do tmp1_ = 1_c_int, size(y)
          call closure2_(y(tmp1_), flags(tmp1_))
      
        end do
      
      
        call closure2_((x + 1.0_c_double), next_flag)
      
        contains
          subroutine positive(value, res)
            use iso_c_binding, only: c_double
            implicit none
      
            real(c_double), intent(in) :: value
            logical, intent(out) :: res ! logical
      
      
            res = (value > 0.0_c_double)
          end subroutine
          subroutine closure2_(value, res)
            use iso_c_binding, only: c_double, c_int
            implicit none
      
            real(c_double), intent(in) :: value
            integer(c_int), intent(out) :: res ! logical
      
      
            res = (value > 0.0_c_double)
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
        int* const opposite__,
        int* const flags__,
        int* const next_flag__,
        const R_xlen_t y__len_);
      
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
        
        if (x__len_ != 1)
          Rf_error("length(x) must be 1, not %0.f",
                    (double)x__len_);
        const R_xlen_t opposite__len_ = (1);
        SEXP opposite = PROTECT(Rf_allocVector(LGLSXP, opposite__len_));
        int* opposite__ = LOGICAL(opposite);
        const R_xlen_t flags__len_ = y__len_;
        SEXP flags = PROTECT(Rf_allocVector(LGLSXP, flags__len_));
        int* flags__ = LOGICAL(flags);
        const R_xlen_t next_flag__len_ = (1);
        SEXP next_flag = PROTECT(Rf_allocVector(LGLSXP, next_flag__len_));
        int* next_flag__ = LOGICAL(next_flag);
        
        fn(
          x__,
          y__,
          opposite__,
          flags__,
          next_flag__,
          y__len_);
        
        SEXP _ans = PROTECT(Rf_allocVector(VECSXP, 3));
        SET_VECTOR_ELT(_ans, 0, opposite);
        SET_VECTOR_ELT(_ans, 1, flags);
        SET_VECTOR_ELT(_ans, 2, next_flag);
        SEXP _names = PROTECT(Rf_allocVector(STRSXP, 3));
        SET_STRING_ELT(_names, 0, Rf_mkChar("opposite"));
        SET_STRING_ELT(_names, 1, Rf_mkChar("flags"));
        SET_STRING_ELT(_names, 2, Rf_mkChar("next_flag"));
        Rf_setAttrib(_ans, R_NamesSymbol, _names);
        UNPROTECT(5);
        return _ans;
      }

# logical bindings and logical expressions can share a closure

    Code
      fn
    Output
      function(x) {
          declare(type(x = logical(NA)))
          flip <- function(value) !value
          negated <- flip(x)
          original <- flip(!x)
          list(negated = negated, original = original)
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(x, negated, original, x__len_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_int, c_null_char, c_ptrdiff_t
        implicit none
      
        ! manifest start
        ! sizes
        integer(c_ptrdiff_t), intent(in), value :: x__len_
      
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        integer(c_int), intent(in) :: x(x__len_) ! logical
        integer(c_int), intent(out) :: negated(x__len_) ! logical
        integer(c_int), intent(out) :: original(x__len_) ! logical
        ! manifest end
      
      
      
        call flip(x, negated)
        if (quickr_err_msg(1) /= c_null_char) return
        call closure1_((.not. (x/=0)), original)
        if (quickr_err_msg(1) /= c_null_char) return
      
        contains
          subroutine flip(value, res)
            use iso_c_binding, only: c_int, c_ptrdiff_t
            implicit none
      
            integer(c_int), intent(in) :: value(:) ! logical
            integer(c_int), intent(out) :: res(:) ! logical
      
      
            if (size((.not. (value/=0)), 1, kind=c_ptrdiff_t) /= size(res, 1, kind=c_ptrdiff_t)) then
              call quickr_set_error_msg("closure result shape does not match output shape")
              return
            end if
            res = (.not. (value/=0))
          end subroutine
          subroutine closure1_(value, res)
            use iso_c_binding, only: c_int, c_ptrdiff_t
            implicit none
      
            logical, intent(in) :: value(:) ! logical
            integer(c_int), intent(out) :: res(:) ! logical
      
      
            if (size((.not. value), 1, kind=c_ptrdiff_t) /= size(res, 1, kind=c_ptrdiff_t)) then
              call quickr_set_error_msg("closure result shape does not match output shape")
              return
            end if
            res = (.not. value)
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
        const int* const x__,
        int* const negated__,
        int* const original__,
        const R_xlen_t x__len_,
        char* quickr_err_msg);
      
      SEXP fn_(SEXP _args) {
        // x
        _args = CDR(_args);
        SEXP x = CAR(_args);
        if (TYPEOF(x) != LGLSXP) {
          Rf_error("typeof(x) must be 'logical', not '%s'", Rf_type2char(TYPEOF(x)));
        }
        const int* const x__ = LOGICAL(x);
        const R_xlen_t x__len_ = Rf_xlength(x);
        
        const R_xlen_t negated__len_ = x__len_;
        SEXP negated = PROTECT(Rf_allocVector(LGLSXP, negated__len_));
        int* negated__ = LOGICAL(negated);
        const R_xlen_t original__len_ = x__len_;
        SEXP original = PROTECT(Rf_allocVector(LGLSXP, original__len_));
        int* original__ = LOGICAL(original);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        fn(
          x__,
          negated__,
          original__,
          x__len_,
          quickr_err_msg);
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        SEXP _ans = PROTECT(Rf_allocVector(VECSXP, 2));
        SET_VECTOR_ELT(_ans, 0, negated);
        SET_VECTOR_ELT(_ans, 1, original);
        SEXP _names = PROTECT(Rf_allocVector(STRSXP, 2));
        SET_STRING_ELT(_names, 0, Rf_mkChar("negated"));
        SET_STRING_ELT(_names, 1, Rf_mkChar("original"));
        Rf_setAttrib(_ans, R_NamesSymbol, _names);
        UNPROTECT(4);
        return _ans;
      }

# a logical input can supply an optional closure argument

    Code
      fn
    Output
      function(flag) {
          declare(type(flag = logical(1)))
          flip <- function(value = NULL) {
            if (is.null(value)) {
              value <- FALSE
            }
            !value
          }
          flip((flag))
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(flag, out_) bind(c)
        use iso_c_binding, only: c_int
        implicit none
      
        ! manifest start
        ! args
        integer(c_int), intent(in) :: flag ! logical
        integer(c_int), intent(out) :: out_ ! logical
        ! manifest end
      
      
      
        call flip(flag, out_)
      
        contains
          subroutine flip(value, res)
            use iso_c_binding, only: c_int
            implicit none
      
            integer(c_int), intent(in), optional :: value ! logical
            integer(c_int), intent(out) :: res ! logical
            integer(c_int) :: value__local_ ! logical
      
            if (present(value)) then
              value__local_ = value
            end if
            if ((.not. present(value))) then
              value__local_ = .false.
            end if
            res = (.not. (value__local_/=0))
          end subroutine
      end subroutine
    Code
      cat(cwrapper)
    Output
      #define R_NO_REMAP
      #include <R.h>
      #include <Rinternals.h>
      
      
      extern void fn(const int* const flag__, int* const out___);
      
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
        SEXP out_ = PROTECT(Rf_allocVector(LGLSXP, out___len_));
        int* out___ = LOGICAL(out_);
        
        fn(flag__, out___);
        
        UNPROTECT(1);
        return out_;
      }

