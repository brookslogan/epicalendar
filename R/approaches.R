#' @export
s3only_simple <- function(x) {
  new_vctr(x, class = "s3only_simple")
}

#' @method vec_arith s3only_simple
#' @export
#' @export vec_arith.s3only_simple
vec_arith.s3only_simple <- function(op, x, y, ...) {
  UseMethod("vec_arith.s3only_simple", y)
}

#' @method vec_arith.s3only_simple integer
#' @export
vec_arith.s3only_simple.integer <- function(op, x, y, ...) {
  switch(
    op,
    "+" = new_vctr(unclass(x) + 7L*y, class = "s3only_simple"),
    "-" = new_vctr(unclass(x) - 7L*y, class = "s3only_simple"),
    stop_incompatible_op(op, x, y)
  )
}

#' @method vec_arith.s3only_simple default
#' @export
vec_arith.s3only_simple.default <- function(op, x, y, ...) {
  stop_incompatible_op(op, x, y)
}

# GOOD:
# s3only_simple(1:5) + 5L

# BAD:
# s3only_simple(1:5) + as.difftime(5, units = "secs")
# as.difftime(5, units = "secs") + s3only_simple(1:5)



#' @export
s3only_wrapped <- function(x) {
  new_vctr(list(x), class = "s3only_wrapped")
}

#' @method vec_arith s3only_wrapped
#' @export
#' @export vec_arith.s3only_wrapped
vec_arith.s3only_wrapped <- function(op, x, y, ...) {
  UseMethod("vec_arith.s3only_wrapped", y)
}

#' @method vec_arith.s3only_wrapped integer
#' @export
vec_arith.s3only_wrapped.integer <- function(op, x, y, ...) {
  switch(
    op,
    "+" = new_vctr(list(unclass(x)[[1L]] + 7L*y), class = "s3only_wrapped"),
    "-" = new_vctr(list(unclass(x)[[1L]] - 7L*y), class = "s3only_wrapped"),
    stop_incompatible_op(op, x, y)
  )
}

#' @method vec_arith.s3only_wrapped default
#' @export
vec_arith.s3only_wrapped.default <- function(op, x, y, ...) {
  stop_incompatible_op(op, x, y)
}

#' @export
vec_proxy.s3only_wrapped <- function(x, ...) {
  return (x[[1L]])
}

# GOOD:
# s3only_wrapped(1:5) + 5L

# OKAY, BUT NOT GREAT:
# s3only_wrapped(1:5) + as.difftime(5, units = "secs")
# as.difftime(5, units = "secs") + s3only_wrapped(1:5)



setOldClass("difftime") # FIXME might need more information to be correct / compatible with other oldclasses of it



#' @export
s4only_contains <- setClass("s4only_contains", contains = "numeric")
# XXX probably over-inheriting

#' @export
setMethod("initialize", "s4only_contains", function(.Object, dat, ...) {
  S3Part(.Object) <- dat
  .Object
})

#' @export
setMethod("+", c(e1 = "s4only_contains", e2 = "integer"), function(e1, e2) {
  e1@.Data <- e1@.Data + 7L*e2
  e1
  # might potentially be able to dispatch to vec_arith via callNextMethod ??
})
#' @export
setMethod("+", c(e1 = "s4only_contains", e2 = "difftime"), function(e1, e2) {
  stop("no") # placeholder for real operation or improved error message
})
#' @export
setMethod("+", c(e1 = "difftime", e2 = "s4only_contains"), function(e1, e2) {
  stop("no")
})

# GOOD:
# s4only_contains(1:5) + 5L
# s4only_contains(1:5) + as.difftime(5, units = "secs")
# as.difftime(5, units = "secs") + s4only_contains(1:5)





#' @export
s4only_slot <- setClass("s4only_slot", slots = c(dat = "numeric"))

#' @export
setMethod("initialize", "s4only_slot", function(.Object, dat, ...) {
  .Object@dat <- dat
  .Object
})

#' @export
setMethod("+", c(e1 = "s4only_slot", e2 = "integer"), function(e1, e2) {
  e1@dat <- e1@dat + 7L*e2
  e1
})
#' @export
setMethod("+", c(e1 = "s4only_slot", e2 = "difftime"), function(e1, e2) {
  stop("no")
})
#' @export
setMethod("+", c(e1 = "difftime", e2 = "s4only_slot"), function(e1, e2) {
  stop("no")
})

# GOOD:
# s4only_slot(dat = 1:5) + 5L
# s4only_slot(dat = 1:5) + as.difftime(5, units = "secs")
# as.difftime(5, units = "secs") + s4only_slot(dat = 1:5)



# TODO S3 + S4 approaches; Methods_for_S3, setOldClass

# setOldClass("vctrs_vec")
# setOldClass("s3s4_oldclass")
setOldClass(c("s3s4_oldclass", "vctrs_vctr"))

#' @export
s3s4_oldclass <- function(x) {
  new_vctr(x, class = "s3s4_oldclass")
}

#' @method vec_arith s3s4_oldclass
#' @export
#' @export vec_arith.s3s4_oldclass
vec_arith.s3s4_oldclass <- function(op, x, y, ...) {
  # print("at vec_arith")
  UseMethod("vec_arith.s3s4_oldclass", y)
}

#' @method vec_arith.s3s4_oldclass default
#' @export
vec_arith.s3s4_oldclass.default <- function(op, x, y, ...) {
  stop_incompatible_op(op, x, y)
}

#' @method vec_arith.s3s4_oldclass integer
#' @export
vec_arith.s3s4_oldclass.integer <- function(op, x, y, ...) {
  switch(
    op,
    # XXX some fix may have made it possible to use @.Data here
    "+" = new_vctr(unclass(x) + 7L*y, class = "s3s4_oldclass"),
    "-" = new_vctr(unclass(x) - 7L*y, class = "s3s4_oldclass"),
    stop_incompatible_op(op, x, y)
  )
}


# #' @export
# setMethod("+", c(e1 = "s3s4_oldclass", e2 = "integer"), function(e1, e2) {
#   # print("HERE")
#   asS4(new_vctr(unclass(e1) + e2, class = "s3s4_oldclass"))
# })

# # XXX these implementations would be inherited by s3s4_contains, but yield
# # s3s4_oldclass results that (may?) have the S4 flag set, rather than
# # s3s4_contains results:

# #' @export
# setMethod("+", c(e1 = "s3s4_oldclass", e2 = "integer"), function(e1, e2) {
#   # NOTE this only triggers for s3s4_contains, not s3s4_oldclass
#   new_vctr(unclass(e1) + 7L*e2, class = "s3s4_oldclass")
# })
# #' @export
# setMethod("+", c(e1 = "s3s4_oldclass", e2 = "difftime"), function(e1, e2) {
#   stop("DOESN'T (DIRECTLY) TRIGGER")
# })
# #' @export
# setMethod("+", c(e1 = "difftime", e2 = "s3s4_oldclass"), function(e1, e2) {
#   stop("DOESN'T (DIRECTLY) TRIGGER")
# })

# GOOD:
# s3s4_oldclass(1:5) + 5L

# BAD (likely from primitives not finding S4 flag):
# s3s4_oldclass(1:5) + as.difftime(5, units = "secs")
# as.difftime(5, units = "secs") + s3s4_oldclass(1:5)


#' @export
s3s4_contains <- setClass("s3s4_contains", contains = "s3s4_oldclass")

#' @export
setMethod("initialize", "s3s4_contains", function(.Object, dat, ...) {
  # .Object@.Data <- new_vctr(dat, class = "s3s4_oldclass")
  # S3Part(.Object) <- new_vctr(dat, class = "s3s4_oldclass")
  S3Part(.Object, strictS3 = TRUE) <- new_vctr(dat, class = "s3s4_oldclass")
  .Object
})

#' @export
setMethod("+", c(e1 = "s3s4_contains", e2 = "integer"), function(e1, e2) {
  # S3Part(e1) <- S3Part(e1) + e2
  S3Part(e1, strictS3 = TRUE) <- S3Part(e1, strictS3 = TRUE) + e2
  e1
})
#' @export
setMethod("+", c(e1 = "s3s4_contains", e2 = "difftime"), function(e1, e2) {
  stop("no")
})
#' @export
setMethod("+", c(e1 = "difftime", e2 = "s3s4_contains"), function(e1, e2) {
  stop("no")
})

# not using strictS3 can lead to issues printing sometimes due to S4 flag set

# GOOD, though default print isn't so great:
# s3s4_contains(s3s4_oldclass(1:5)) + 5L
# s3s4_contains(s3s4_oldclass(1:5)) + as.difftime(5, units = "secs")
# as.difftime(5, units = "secs") + s3s4_contains(s3s4_oldclass(1:5))

# GOOD, this is caught!
# s3s4_contains(s3s4_oldclass(1:5)) + 5

# XXX ??? (maybe due to not using strictS3 = TRUE):
# s3s4_contains(s3s4_oldclass(1:5)) |> S3Part() |> attributes()
# s3s4_contains(1:5) |> S3Part() |> attributes()




# # FIXME "structure" below is from `ts` example; is it appropriate?
# # FIXME probably misunderstanding purpose of S4Class... S4Class is supposed to be pre-existing because it provides a slot spec

# #' @export
# s3s4_contains2_inner <- setClass("s3s4_contains2_inner", contains = "structure")
# setOldClass(c("s3s4_oldclass", "vctrs_vctr"), S4Class = "s3s4_contains2_inner")
# FIXME probably it's not the right thing, plus it messes up other things involving vctrs_vctr

# # s3s4_contains2 <- setClass("s3s4_contains2", contains = "s3s4_oldclass")

# #' @export
# s3s4_contains2 <- setClass("s3s4_contains2", contains = "s3s4_contains2_inner")

# # s3s4_contains2(s3s4_oldclass(1:4))
# # getClass("s3s4_contains2") |> getSlots()

# #' @export
# setMethod("initialize", "s3s4_contains2", function(.Object, dat, ...) {
#   # .Object@.Data <- new_vctr(dat, class = "s3s4_oldclass")
#   S3Part(.Object) <- new_vctr(dat, class = "s3s4_oldclass")
#   .Object
# })

# # GOOD, though default print isn't so great:
# # s3s4_contains2(s3s4_oldclass(1:5)) + 5L
# # s3s4_contains2(s3s4_oldclass(1:5)) + as.difftime(5, units = "secs")
# # as.difftime(5, units = "secs") + s3s4_contains2(s3s4_oldclass(1:5))

# # need to override this too:
# # s3s4_contains2(s3s4_oldclass(1:5)) + 5




#' @export
s3s4_oldclass2 <- function(x) {
  asS4(new_vctr(x, class = "s3s4_oldclass2"))
}

# These wouldn't actually be used:

# #' @method vec_arith s3s4_oldclass2
# #' @export
# #' @export vec_arith.s3s4_oldclass2
# vec_arith.s3s4_oldclass2 <- function(op, x, y, ...) {
#   UseMethod("vec_arith.s3s4_oldclass2", y)
# }

# #' @method vec_arith.s3s4_oldclass2 integer
# #' @export
# vec_arith.s3s4_oldclass2.integer <- function(op, x, y, ...) {
#   switch(
#     op,
#     "+" = asS4(new_vctr(unclass(x) + y, class = "s3s4_oldclass2")),
#     "-" = asS4(new_vctr(unclass(x) - y, class = "s3s4_oldclass2")),
#     stop_incompatible_op(op, x, y)
#   )
# }

# # FIXME should probably be a class vector?
# setOldClass("s3s4_oldclass2")
setOldClass(c("s3s4_oldclass2", "vctrs_vctr"))

#' @export
setMethod("+", c(e1 = "s3s4_oldclass2", e2 = "integer"), function(e1, e2) {
  # print("HERE")
  asS4(new_vctr(asS4(e1, FALSE) + 7L*e2, class = "s3s4_oldclass2"))
})
#' @export
setMethod("+", c(e1 = "s3s4_oldclass2", e2 = "difftime"), function(e1, e2) {
  stop("no")
})
#' @export
setMethod("+", c(e1 = "difftime", e2 = "s3s4_oldclass2"), function(e1, e2) {
  stop("no")
})

# Default `show` gives a confusing error message.

#' @ export
setMethod("show", "s3s4_oldclass2", function(object) {
  print(asS3(object, complete = FALSE))
})

# GOOD:
# s3s4_oldclass2(s3s4_oldclass2(1:5)) + 5L
# s3s4_oldclass2(s3s4_oldclass2(1:5)) + as.difftime(5, units = "secs")
# as.difftime(5, units = "secs") + s3s4_oldclass2(s3s4_oldclass2(1:5))



#' @export
s3s4_oldclass3 <- function(x) {
  asS4(new_vctr(x, class = "s3s4_oldclass3"))
}

# These wouldn't actually be used:

# #' @method vec_arith s3s4_oldclass3
# #' @export
# #' @export vec_arith.s3s4_oldclass3
# vec_arith.s3s4_oldclass3 <- function(op, x, y, ...) {
#   UseMethod("vec_arith.s3s4_oldclass3", y)
# }

# #' @method vec_arith.s3s4_oldclass3 integer
# #' @export
# vec_arith.s3s4_oldclass3.integer <- function(op, x, y, ...) {
#   switch(
#     op,
#     "+" = asS4(new_vctr(unclass(x) + y, class = "s3s4_oldclass3")),
#     "-" = asS4(new_vctr(unclass(x) - y, class = "s3s4_oldclass3")),
#     stop_incompatible_op(op, x, y)
#   )
# }

setOldClass("s3s4_oldclass3")

#' @export
setMethod("+", c(e1 = "s3s4_oldclass3", e2 = "integer"), function(e1, e2) {
  asS4(new_vctr(unclass(e1) + 7L*e2, class = "s3s4_oldclass3"))
})
#' @export
setMethod("+", c(e1 = "s3s4_oldclass3", e2 = "difftime"), function(e1, e2) {
  stop("no")
})
#' @export
setMethod("+", c(e1 = "difftime", e2 = "s3s4_oldclass3"), function(e1, e2) {
  stop("no")
})

# Default `show` gives a confusing error message.

#' @ export
setMethod("show", "s3s4_oldclass3", function(object) {
  print(asS3(object, complete = FALSE))
})

# GOOD:
# s3s4_oldclass3(s3s4_oldclass(1:5)) + 5L
# s3s4_oldclass3(s3s4_oldclass(1:5)) + as.difftime(5, units = "secs")
# as.difftime(5, units = "secs") + s3s4_oldclass3(s3s4_oldclass(1:5))



#' @export
s3s4_wrapped_oldclass4 <- function(x) {
  asS4(new_vctr(list(x), class = "s3s4_wrapped_oldclass4"))
}

#' @export
vec_proxy.s3s4_wrapped_oldclass4 <- function(x) {
  # Use `unclass` rather than `asS4(,FALSE)` for speed as `[[` appears to work
  # even with S4 bit set:
  unclass(x)[[1L]]
}

setOldClass("s3s4_wrapped_oldclass4")

#' @export
setMethod("+", c(e1 = "s3s4_wrapped_oldclass4", e2 = "integer"), function(e1, e2) {
  asS4(new_vctr(list(unclass(e1)[[1L]] + 7L*e2), class = "s3s4_wrapped_oldclass4"))
})
#' @export
setMethod("+", c(e1 = "s3s4_wrapped_oldclass4", e2 = "difftime"), function(e1, e2) {
  stop("no")
})
#' @export
setMethod("+", c(e1 = "difftime", e2 = "s3s4_wrapped_oldclass4"), function(e1, e2) {
  stop("no")
})

#' @ export
setMethod("show", "s3s4_wrapped_oldclass4", function(object) {
  print(asS3(object, complete = FALSE))
})

# GOOD:
# s3s4_wrapped_oldclass4(1:5) + 5L
# s3s4_wrapped_oldclass4(1:5) + as.difftime(5, units = "secs")
# as.difftime(5, units = "secs") + s3s4_wrapped_oldclass4(1:5)



s3s4_oldclass5_class_arg_for_vctrs <- `attr<-`("s3s4_oldclass5", "package", "epicalendar")
s3s4_oldclass5_s3_class <- c("s3s4_oldclass5", "vctrs_vctr")

#' @export
s3s4_oldclass5 <- function(x) {
  # XXX not getting class attr package attr out of this, vctrs must drop; consider reintroducing.
  asS4(new_vctr(x, class = s3s4_oldclass5_class_arg_for_vctrs, .S3Class = s3s4_oldclass5_s3_class))
}

setOldClass(s3s4_oldclass5_s3_class, prototype = s3s4_oldclass5(integer(0L)))

# probably want to override some initialize and coerce S4 methods


# this sort of approach works:

#' @export
setMethod("+", c(e1 = "s3s4_oldclass5", e2 = "integer"), function(e1, e2) {
  asS4(new_vctr(unclass(asS4(e1, FALSE, FALSE)) + 7L*e2, class = s3s4_oldclass5_class_arg_for_vctrs, .S3Class = s3s4_oldclass5_s3_class))
})

# this also works, but may be a bit slower:

# #' @method vec_arith s3s4_oldclass5
# #' @export
# #' @export vec_arith.s3s4_oldclass5
# vec_arith.s3s4_oldclass5 <- function(op, x, y, ...) {
#   UseMethod("vec_arith.s3s4_oldclass5", y)
# }

# #' @method vec_arith.s3s4_oldclass5 integer
# #' @export
# vec_arith.s3s4_oldclass5.integer <- function(op, x, y, ...) {
#   # maybe don't route through new_vctr here.  Maybe just set up a vec_restore that doesn't use it.
#   switch(
#     op,
#     "+" = asS4(new_vctr(unclass(asS4(x, FALSE, FALSE)) + 7L*y, class = s3s4_oldclass5_class_arg_for_vctrs, .S3Class = s3s4_oldclass5_s3_class), TRUE),
#     "-" = asS4(new_vctr(unclass(asS4(x, FALSE, FALSE)) - 7L*y, class = s3s4_oldclass5_class_arg_for_vctrs, .S3Class = s3s4_oldclass5_s3_class), TRUE),
#     stop_incompatible_op(op, x, y)
#   )
# }

# #' @method vec_arith.s3s4_oldclass5 default
# #' @export
# vec_arith.s3s4_oldclass5.default <- function(op, x, y, ...) {
#   stop_incompatible_op(op, x, y)
# }

#' @export
setMethod("+", c(e1 = "s3s4_oldclass5", e2 = "difftime"), function(e1, e2) {
  stop("no")
})
#' @export
setMethod("+", c(e1 = "difftime", e2 = "s3s4_oldclass5"), function(e1, e2) {
  stop("no")
})

# Default `show` gives a confusing error message.

#' @ export
setMethod("show", "s3s4_oldclass5", function(object) {
  print(asS3(object, complete = FALSE))
})

# GOOD:
# s3s4_oldclass5(s3s4_oldclass5(1:5)) + 5L
# s3s4_oldclass5(s3s4_oldclass5(1:5)) + as.difftime(5, units = "secs")
# as.difftime(5, units = "secs") + s3s4_oldclass5(s3s4_oldclass5(1:5))

# GOOD:
# s3s4_oldclass5(s3s4_oldclass5(1:5)) + 5
# s3s4_oldclass5(s3s4_oldclass5(1:5)) - 5
# s3s4_oldclass5(s3s4_oldclass5(1:5)) == 5L




# #' @export
# contains_vctr <- setClass("contains_vctr", contains = "vctrs_vctr")

# #' @export
# setMethod("+", c(e1 = "contains_vctr", e2 = "integer"), function(e1, e2) {
#   asS4(new_vctr(list(unclass(e1)[[1L]] + 7L*e2), class = "contains_vctr"))
#   unclass(e1@.Data) + e2
#   # probably can't take advantage of vec_arith if we wanted to
# })
# #' @export
# setMethod("+", c(e1 = "contains_vctr", e2 = "difftime"), function(e1, e2) {
#   stop("no")
# })
# #' @export
# setMethod("+", c(e1 = "difftime", e2 = "contains_vctr"), function(e1, e2) {
#   stop("no")
# })


# #' @export
# s3s4_contains3_inner <- function(x) {
#   new_vctr(x, class = "s3s4_contains3_inner")
# }

# #' @method vec_arith s3s4_contains3_inner
# #' @export
# #' @export vec_arith.s3s4_contains3_inner
# vec_arith.s3s4_contains3_inner <- function(op, x, y, ...) {
#   # print("at vec_arith")
#   UseMethod("vec_arith.s3s4_contains3_inner", y)
# }

# #' @method vec_arith.s3s4_contains3_inner default
# #' @export
# vec_arith.s3s4_contains3_inner.default <- function(op, x, y, ...) {
#   stop_incompatible_op(op, x, y)
# }

# #' @method vec_arith.s3s4_contains3_inner integer
# #' @export
# vec_arith.s3s4_contains3_inner.integer <- function(op, x, y, ...) {
#   switch(
#     op,
#     # XXX some fix may have made it possible to use @.Data here
#     "+" = new_vctr(unclass(x) + 7L*y, class = "s3s4_contains3_inner"),
#     "-" = new_vctr(unclass(x) - y, class = "s3s4_contains3_inner"),
#     stop_incompatible_op(op, x, y)
#   )
# }

# #' @export
# s3s4_contains3 <- setClass("s3s4_contains3", contains = "integer")

# # ??? not sure if this does anything (wanted):
# #' @export
# setOldClass(c("s3s4_contains3_inner", "vctrs_vctr"), S4Class = "s3s4_contains3")

# setMethod("+", c(e1 = "s3s4_contains3"), function(e1, e2) {
#   callNextMethod()
# })

# # s3s4_contains3(1:5)
# # s3s4_contains3(1:5) |> attributes()
# # s3s4_contains3(1:5) |> isS4()

# # s3s4_contains3(1:5) + 5L
# # s3s4_contains3(s3s4_contains3_inner(1:5)) + 5L
# # s3s4_contains3(s3s4_contains3_inner(1:5)) + as.difftime(5, units = "secs")
# # as.difftime(5, units = "secs") + s3s4_contains3(s3s4_contains3_inner(1:5))
# # s3s4_contains3(s3s4_contains3_inner(1:5)) + 5



#' @export
get_value <- function(x) UseMethod("get_value")

#' @export
get_value.s3only_simple <- function(x) unclass(x)

#' @export
get_value.s3only_wrapped <- function(x) unclass(x)[[1L]]

#' @export
get_value.s4only_contains <- function(x) x@.Data

#' @export
get_value.s4only_slot <- function(x) x@dat

#' @export
get_value.s3s4_oldclass <- function(x) unclass(x)

# FIXME while ability to do vvv is / would be nice, maybe in general should fall through to the s3 variant, if that actually works?
#' @export
get_value.s3s4_contains <- function(x) unclass(asS3(x))

#' @export
get_value.s3s4_oldclass2 <- function(x) asS4(x, FALSE)

#' @export
get_value.s3s4_oldclass3 <- function(x) unclass(x)

#' @export
get_value.s3s4_wrapped_oldclass4 <- function(x) vec_proxy(x)

#' @export
get_value.s3s4_oldclass5 <- function(x) `attr<-`(unclass(asS4(x, FALSE, FALSE)), ".S3Class", NULL)



dat <- 1:100 + 1L

# bench::mark(
#   s3only_simple(dat),
#   s3only_wrapped(dat),
#   s4only_contains(dat),
#   s4only_slot(dat = dat),
#   s3s4_oldclass(dat),
#   s3s4_contains(s3s4_oldclass(dat)), # in reality we'd have even more overhead wrapping this in a convenient constructor function
#   s3s4_oldclass2(dat),
#   s3s4_oldclass3(dat),
#   s3s4_wrapped_oldclass4(dat),
#   s3s4_oldclass5(dat),
#   check = FALSE,
#   min_iterations = 5e4,
#   max_iterations = 1e7
# )

#> # A tibble: 10 × 13
#>    expression       min  median `itr/sec` mem_alloc `gc/sec`  n_itr  n_gc total_time result memory time       gc
#>    <bch:expr>   <bch:t> <bch:t>     <dbl> <bch:byt>    <dbl>  <int> <dbl>   <bch:tm> <list> <list> <list>     <list>
#>  1 s3only_simp…  4.28µs  4.61µs   214976.        NA     12.4 103924     6   483.42ms <NULL> <NULL> <bench_tm> <tibble>
#>  2 s3only_wrap…  4.77µs  5.12µs   191235.        NA     14.7  91220     7      477ms <NULL> <NULL> <bench_tm> <tibble>
#>  3 s4only_cont… 60.85µs 64.19µs    15450.        NA     14.5  49953    47      3.23s <NULL> <NULL> <bench_tm> <tibble>
#>  4 s4only_slot… 15.82µs 16.83µs    58894.        NA     14.1  49988    12   848.78ms <NULL> <NULL> <bench_tm> <tibble>
#>  5 s3s4_oldcla…  4.19µs  4.54µs   216598.        NA     14.5 104412     7   482.06ms <NULL> <NULL> <bench_tm> <tibble>
#>  6 s3s4_contai…  56.2µs 58.92µs    16864.        NA     13.8  49959    41      2.96s <NULL> <NULL> <bench_tm> <tibble>
#>  7 s3s4_oldcla…  4.83µs  5.24µs   187757.        NA     14.5  90538     7   482.21ms <NULL> <NULL> <bench_tm> <tibble>
#>  8 s3s4_oldcla…  4.84µs  5.34µs   184467.        NA     14.5  88906     7   481.96ms <NULL> <NULL> <bench_tm> <tibble>
#>  9 s3s4_wrappe…  5.45µs  5.87µs   167510.        NA     12.5  80415     6   480.06ms <NULL> <NULL> <bench_tm> <tibble>
#> 10 s3s4_oldcla…  5.26µs  5.68µs   173757.        NA     14.5  83842     7   482.53ms <NULL> <NULL> <bench_tm> <tibble>

my_s3only_simple <- s3only_simple(dat)
my_s3only_wrapped <- s3only_wrapped(dat)
my_s4only_contains <- s4only_contains(dat)
my_s4only_slot <- s4only_slot(dat = dat)
my_s3s4_oldclass <- s3s4_oldclass(dat)
my_s3s4_contains <- s3s4_contains(s3s4_oldclass(dat))
my_s3s4_oldclass2 <- s3s4_oldclass2(dat)
my_s3s4_oldclass3 <- s3s4_oldclass3(dat)
my_s3s4_wrapped_oldclass4 <- s3s4_wrapped_oldclass4(dat)
my_s3s4_oldclass5 <- s3s4_oldclass5(dat)

# bench::mark(
#   my_s3only_simple |> get_value(),
#   my_s3only_wrapped |> get_value(),
#   my_s4only_contains |> get_value(),
#   my_s4only_slot |> get_value(),
#   my_s3s4_oldclass |> get_value(),
#   my_s3s4_contains |> get_value(),
#   my_s3s4_oldclass2 |> get_value(),
#   my_s3s4_oldclass3 |> get_value(),
#   my_s3s4_wrapped_oldclass4 |> get_value(),
#   my_s3s4_oldclass5 |> get_value(),
#   min_iterations = 1e5,
#   max_iterations = 1e7
# )

#> # A tibble: 10 × 13
#>    expression        min median `itr/sec` mem_alloc `gc/sec`  n_itr  n_gc total_time result memory time       gc
#>    <bch:expr>     <bch:> <bch:>     <dbl> <bch:byt>    <dbl>  <int> <dbl>   <bch:tm> <list> <list> <list>     <list>
#>  1 get_value(my_… 1.17µs 1.27µs   757625.        NA     19.1 356358     9      470ms <int>  <NULL> <bench_tm> <tibble>
#>  2 get_value(my_… 1.28µs 1.38µs   702675.        NA     19.3 291400     8      415ms <int>  <NULL> <bench_tm> <tibble>
#>  3 get_value(my_… 5.53µs 5.88µs   168144.        NA     13.5  99992     8      595ms <int>  <NULL> <bench_tm> <tibble>
#>  4 get_value(my_… 1.07µs 1.15µs   854082.        NA     17.1 400018     8      468ms <int>  <NULL> <bench_tm> <tibble>
#>  5 get_value(my_… 1.18µs 1.27µs   756355.        NA     19.1 356567     9      471ms <int>  <NULL> <bench_tm> <tibble>
#>  6 get_value(my_… 2.02µs 2.19µs   442249.        NA     16.8 211181     8      478ms <int>  <NULL> <bench_tm> <tibble>
#>  7 get_value(my_… 1.71µs 1.88µs   512300.        NA     19.0 242559     9      473ms <int>  <NULL> <bench_tm> <tibble>
#>  8 get_value(my_… 1.25µs 1.34µs   712642.        NA     16.9 337348     8      473ms <int>  <NULL> <bench_tm> <tibble>
#>  9 get_value(my_… 3.95µs  4.3µs   227932.        NA     14.5 109712     7      481ms <int>  <NULL> <bench_tm> <tibble>
#> 10 get_value(my_… 2.14µs 2.37µs   408623.        NA     19.1 192471     9      471ms <int>  <NULL> <bench_tm> <tibble>

# bench::mark(
#   my_s3only_simple + 2L,
#   my_s3only_wrapped + 2L,
#   my_s4only_contains + 2L,
#   my_s4only_slot + 2L,
#   my_s3s4_oldclass + 2L,
#   my_s3s4_contains + 2L,
#   my_s3s4_oldclass2 + 2L,
#   my_s3s4_oldclass3 + 2L,
#   my_s3s4_wrapped_oldclass4 + 2L,
#   my_s3s4_oldclass5 + 2L,
#   check = FALSE,
#   min_iterations = 1e5,
#   max_iterations = 1e7
# )

#> # A tibble: 10 × 13
#>    expression        min  median `itr/sec` mem_alloc `gc/sec` n_itr  n_gc total_time result memory time       gc
#>    <bch:expr>    <bch:t> <bch:t>     <dbl> <bch:byt>    <dbl> <int> <dbl>   <bch:tm> <list> <list> <list>     <list>
#>  1 my_s3only_si… 10.81µs 11.78µs    82600.        NA     12.4 99985    15      1.21s <NULL> <NULL> <bench_tm> <tibble>
#>  2 my_s3only_wr… 11.94µs  12.8µs    77447.        NA     12.4 99984    16      1.29s <NULL> <NULL> <bench_tm> <tibble>
#>  3 my_s4only_co… 74.83µs 78.44µs    12623.        NA     12.3 99903    97      7.91s <NULL> <NULL> <bench_tm> <tibble>
#>  4 my_s4only_sl… 12.73µs 13.71µs    72144.        NA     13.7 99981    19      1.39s <NULL> <NULL> <bench_tm> <tibble>
#>  5 my_s3s4_oldc…  10.8µs 11.55µs    85699.        NA     12.9 99985    15      1.17s <NULL> <NULL> <bench_tm> <tibble>
#>  6 my_s3s4_cont… 89.34µs 96.55µs    10242.        NA     13.7 99866   134      9.75s <NULL> <NULL> <bench_tm> <tibble>
#>  7 my_s3s4_oldc…   8.6µs  9.26µs   105493.        NA     14.8 99986    14   947.79ms <NULL> <NULL> <bench_tm> <tibble>
#>  8 my_s3s4_oldc…  7.98µs  8.48µs   116858.        NA     14.0 99988    12   855.64ms <NULL> <NULL> <bench_tm> <tibble>
#>  9 my_s3s4_wrap…     9µs   9.7µs   102035.        NA     14.3 99986    14   979.91ms <NULL> <NULL> <bench_tm> <tibble>
#> 10 my_s3s4_oldc…  9.29µs 10.08µs    98148.        NA     13.7 99986    14      1.02s <NULL> <NULL> <bench_tm> <tibble>

# FIXME note that approaches with the S4 flag set will automatically inherit
# some behaviors for obj + integer and obj + double. In certain cases, they may
# match the behavior we actually want, but in general, we need the ability to
# override these behaviors. Unlike S3 + difftime, that is straightforward, as
# demonstrated with the obj + integer example. However, that does mean that
# there could be a wide range of behaviors that need to be manually disabled, or
# that they need to be combined with a list-wrap approach like s3only_wrapped to
# help at least get some sort of hard failure when unintended numerical
# operation defaults are used.

# my_s3only_simple + 2
# my_s3only_wrapped + 2
# my_s4only_contains + 2 # no error by default
# my_s4only_slot + 2 # nonideal error message by default
# my_s3s4_oldclass + 2
# my_s3s4_contains + 2
# my_s3s4_oldclass2 + 2
# my_s3s4_oldclass3 + 2 # no error by default

# bench::mark(
#   get_value(s3only_simple(1:1000) + 2L),
#   get_value(s3only_wrapped(1:1000) + 2L),
#   get_value(s4only_contains(1:1000) + 2L),
#   get_value(s4only_slot(dat = 1:1000) + 2L),
#   get_value(s3s4_oldclass(1:1000) + 2L),
#   get_value(s3s4_contains(s3s4_oldclass(1:1000)) + 2L),
#   get_value(s3s4_oldclass2(1:1000) + 2L),
#   get_value(s3s4_oldclass3(1:1000) + 2L),
#   get_value(s3s4_wrapped_oldclass4(1:1000) + 2L),
#   get_value(s3s4_oldclass5(1:1000) + 2L),
#   min_iterations = 1e5,
#   max_iterations = 1e7
# )

#> # A tibble: 10 × 13
#>    expression        min  median `itr/sec` mem_alloc `gc/sec` n_itr  n_gc total_time result memory time       gc
#>    <bch:expr>    <bch:t> <bch:t>     <dbl> <bch:byt>    <dbl> <int> <dbl>   <bch:tm> <list> <list> <list>     <list>
#>  1 get_value(s3…  19.1µs  20.4µs    48061.        NA     11.5 99976    24      2.08s <int>  <NULL> <bench_tm> <tibble>
#>  2 get_value(s3…  21.4µs  22.7µs    43738.        NA     11.4 99974    26      2.29s <int>  <NULL> <bench_tm> <tibble>
#>  3 get_value(s4… 165.2µs 172.8µs     5748.        NA     11.5 99801   199     17.36s <int>  <NULL> <bench_tm> <tibble>
#>  4 get_value(s4…  33.3µs  35.4µs    27711.        NA     13.0 99953    47      3.61s <int>  <NULL> <bench_tm> <tibble>
#>  5 get_value(s3…  18.9µs  20.2µs    48989.        NA     11.8 99976    24      2.04s <int>  <NULL> <bench_tm> <tibble>
#>  6 get_value(s3… 157.5µs 167.9µs     5910.        NA     13.1 99779   221     16.88s <int>  <NULL> <bench_tm> <tibble>
#>  7 get_value(s3…  17.2µs  19.1µs    51942.        NA     13.0 99975    25      1.93s <int>  <NULL> <bench_tm> <tibble>
#>  8 get_value(s3…  16.6µs  18.2µs    54454.        NA     12.5 99977    23      1.84s <int>  <NULL> <bench_tm> <tibble>
#>  9 get_value(s3…  21.8µs  23.7µs    41769.        NA     12.1 99971    29      2.39s <int>  <NULL> <bench_tm> <tibble>
#> 10 get_value(s3…  19.4µs    21µs    47004.        NA     13.2 99972    28      2.13s <int>  <NULL> <bench_tm> <tibble>

# my_s3only_simple + as.difftime(2, units = "secs")
# my_s3only_wrapped + as.difftime(2, units = "secs")
# my_s4only_contains + as.difftime(2, units = "secs")
# my_s4only_slot + as.difftime(2, units = "secs")
# my_s3s4_oldclass + as.difftime(2, units = "secs")
# my_s3s4_contains + as.difftime(2, units = "secs")
# my_s3s4_oldclass2 + as.difftime(2, units = "secs")
# my_s3s4_oldclass3 + as.difftime(2, units = "secs")
# my_s3s4_wrapped_oldclass4 + as.difftime(2, units = "secs")
# my_s3s4_oldclass5 + as.difftime(2, units = "secs")
