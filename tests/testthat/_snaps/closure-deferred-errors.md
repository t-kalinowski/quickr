# a lazy closure runs earlier draws before an invalid loop

    Code
      fn
    Output
      function(flag) {
          declare(type(flag = logical(1)))
          predicate <- function() {
            draw <- runif(1)
            for (i in seq(1L, 2L, by = 0L)) {}
            TRUE
          }
          flag && predicate()
        }
      <environment: 0x0>
    Code
      cat(fsub)
    Output
      subroutine fn(flag, out_, quickr_err_msg) bind(c)
        use iso_c_binding, only: c_char, c_double, c_int, c_null_char
        implicit none
      
        ! manifest start
        ! error
        character(kind=c_char), intent(inout) :: quickr_err_msg(256)
      
        ! args
        integer(c_int), intent(in) :: flag ! logical
        integer(c_int), intent(out) :: out_ ! logical
      
        ! locals
        logical :: tmp1_ ! logical
        ! manifest end
      
        interface
          function unif_rand() bind(c, name = "unif_rand") result(u)
            use iso_c_binding, only: c_double
            real(c_double) :: u
          end function unif_rand
        end interface
      
      
      
        tmp1_ = (flag/=0)
        if (tmp1_) then
          block
            logical :: btmp1_ ! logical
      
            call predicate(btmp1_)
            if (quickr_err_msg(1) /= c_null_char) return
            if (.true.) then
              call quickr_set_error_msg("invalid '(to - from)/by'")
              return
            end if
            tmp1_ = .false.
          end block
        end if
        out_ = tmp1_
      
        contains
          subroutine predicate(res)
            use iso_c_binding, only: c_double
            implicit none
      
            logical, intent(out) :: res ! logical
            real(c_double) :: draw
      
            draw = unif_rand()
            if (.true.) then
              call quickr_set_error_msg("invalid '(to - from)/by'")
              return
            end if
      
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
      #include <R_ext/Random.h>
      
      
      extern void fn(
        const int* const flag__,
        int* const out___,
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
        SEXP out_ = PROTECT(Rf_allocVector(LGLSXP, out___len_));
        int* out___ = LOGICAL(out_);
        
        char quickr_err_msg[256];
        quickr_err_msg[0] = '\0';
        
        
        GetRNGstate();
        fn(flag__, out___, quickr_err_msg);
        PutRNGstate();
        if (quickr_err_msg[0] != '\0') {
          Rf_error("%s", quickr_err_msg);
        }
        
        UNPROTECT(1);
        return out_;
      }

