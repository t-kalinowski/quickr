# All four operations can supply values, index sections or loop bounds.
register_r2f_handler(
  c(":", "seq", "seq_len", "seq_along"),
  function(args, scope, ..., request) {
    seq_like_r2f(request$op, args, scope, ..., use = request$use)
  }
)
