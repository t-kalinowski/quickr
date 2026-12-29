# r2f-dimensions.R
# Handlers for dimension queries: length, nrow, ncol, dim

# Reading a bind(c) logical converts its elements. A shape inquiry can
# use the original storage without evaluating that conversion.
shape_operand <- function(x) {
  if (isTRUE(x@logical_booleanized) && !is.null(x@value@name)) {
    Fortran(x@value@name, x@value)
  } else {
    x
  }
}

# SIZE and SHAPE can skip evaluation of the array elements. Finish
# pending effects before asking for the shape, including for seq_along().
lower_shape_operand <- function(expr, scope, ..., hoist) {
  x <- lower_r2f_operand_in_order(expr, scope, ..., hoist = hoist)
  shape_operand(x)
}

register_r2f_handler(
  c("length", "nrow", "ncol", "dim"),
  function(args, scope, ..., hoist, request) {
    x <- lower_shape_operand(args[[1L]], scope, ..., hoist = hoist)
    switch(
      request$op,
      length = {
        if (passes_as_scalar(x@value) && !renders_as_array_constructor(x)) {
          Fortran("1_c_int", Variable("integer"))
        } else {
          Fortran(glue("size({x})"), Variable("integer"))
        }
      },
      nrow = Fortran(glue("size({x}, 1)"), Variable("integer")),
      ncol = Fortran(glue("size({x}, 2)"), Variable("integer")),
      dim = Fortran(glue("shape({x})"), Variable("integer", x@value@rank))
    )
  }
)
