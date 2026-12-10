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
s3only_choose <- function(x) {
  new_vctr(x, class = "s3only_choose")
}

#' @method vec_arith s3only_choose
#' @export
#' @export vec_arith.s3only_choose
vec_arith.s3only_choose <- function(op, x, y, ...) {
  UseMethod("vec_arith.s3only_choose", y)
}

#' @method vec_arith.s3only_choose default
#' @export
vec_arith.s3only_choose.default <- function(op, x, y, ...) {
  stop_incompatible_op(op, x, y)
}

#' @method vec_arith.s3only_choose integer
#' @export
vec_arith.s3only_choose.integer <- function(op, x, y, ...) {
  # FIXME probably not a good idea.  should require difftime or
  # "nintervals" sort of object, not just untagged integer
  switch(
    op,
    "+" = new_vctr(unclass(x) + 7L*y, class = "s3only_choose"),
    "-" = new_vctr(unclass(x) - 7L*y, class = "s3only_choose"),
    stop_incompatible_op(op, x, y)
  )
}

#' @method vec_arith.s3only_choose difftime
#' @export
vec_arith.s3only_choose.difftime <- function(op, x, y, ...) {
  y <- vctrs::vec_cast(as.numeric(y, units = "weeks"), integer())
  switch(
    op,
    "+" = new_vctr(unclass(x) + 7L*y, class = "s3only_choose"),
    "-" = new_vctr(unclass(x) - 7L*y, class = "s3only_choose"),
    stop_incompatible_op(op, x, y)
  )
}

# FIXME this @method roxygen isn't finding the vctrs generic
# #' @method vec_arith.difftime s3only_choose
#' @export
vec_arith.difftime.s3only_choose <- function(op, x, y, ...) {
  vec_arith(op, y, x, ...)
}

#' @export
vec_arith.s3only_choose.default <- function(op, x, y, ...) {
  stop_incompatible_op(op, x, y)
}

#' @export
chooseOpsMethod.s3only_choose <- function(x, y, mx, my, cl, rev) {
  if (inherits(y, "difftime")) TRUE
  else NextMethod()
}

# GOOD:
# s3only_choose(1:5) + 5L
# vec_arith("+", s3only_choose(1:5), as.difftime(5, units = "secs"))
# s3only_choose(1:5) + as.difftime(5, units = "secs")
# s3only_choose(1:5) + as.difftime(5, units = "weeks")
# as.difftime(5, units = "secs") + s3only_choose(1:5)
# as.difftime(5, units = "weeks") + s3only_choose(1:5)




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
# XXX vs. rigid integer / double?

s4only_slot_template <- s4only_slot(dat = integer())

s4only_slot_fast1 <- function(x) {
  stopifnot(is.integer(x))
  slot(s4only_slot_template, "dat", FALSE) <- x
  s4only_slot_template
}

s4only_slot_fast2 <- function(x) {
  stopifnot(is.integer(x))
  `slot<-`(s4only_slot_template, "dat", FALSE, value = x)
}

s4only_slot_fast3 <- function(x) {
  stopifnot(is.integer(x))
  attr(s4only_slot_template, "dat") <- x
  s4only_slot_template
}

s4only_slot_fast4 <- function(x) {
  stopifnot(is.integer(x))
  `attr<-`(s4only_slot_template, "dat", value = x)
}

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
get_value.s3only_choose <- function(x) unclass(x)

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



# dat <- 1:100 + 1L

# bench::mark(
#   s3only_simple(dat),
#   s3only_choose(dat),
#   s3only_wrapped(dat),
#   s4only_contains(dat),
#   s4only_slot(dat = dat),
#   s4only_slot_fast1(dat),
#   s4only_slot_fast2(dat),
#   s4only_slot_fast3(dat),
#   s4only_slot_fast4(dat),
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

#> # A tibble: 15 × 13
#>    expression          min  median `itr/sec` mem_alloc `gc/sec`  n_itr  n_gc total_time result
#>    <bch:expr>      <bch:t> <bch:t>     <dbl> <bch:byt>    <dbl>  <int> <dbl>   <bch:tm> <list>
#>  1 s3only_simple(…  4.91µs  5.38µs   177161.        NA     18.4  77042     8   434.87ms <NULL>
#>  2 s3only_choose(…  4.78µs  5.22µs   185587.        NA     16.0  81422     7   438.73ms <NULL>
#>  3 s3only_wrapped…  5.59µs  6.07µs   158223.        NA     18.1  69764     8   440.92ms <NULL>
#>  4 s4only_contain… 71.55µs 75.61µs    12843.        NA     18.0  49930    70      3.89s <NULL>
#>  5 s4only_slot(da… 17.98µs 19.08µs    51154.        NA     19.4  49981    19   977.08ms <NULL>
#>  6 s4only_slot_fa…  4.07µs  4.46µs   212388.        NA     25.5  91737    11   431.93ms <NULL>
#>  7 s4only_slot_fa…   3.4µs  3.76µs   250494.        NA     23.0 108689    10    433.9ms <NULL>
#>  8 s4only_slot_fa…  3.24µs   3.6µs   261195.        NA     25.4 113245    11   433.56ms <NULL>
#>  9 s4only_slot_fa…  2.76µs  3.08µs   310608.        NA     27.8 134316    12   432.43ms <NULL>
#> 10 s3s4_oldclass(…  4.78µs   5.2µs   186514.        NA     18.9  88944     9   476.88ms <NULL>
#> 11 s3s4_contains(… 65.49µs 68.93µs    14093.        NA     17.8  49937    63      3.54s <NULL>
#> 12 s3s4_oldclass2…  5.51µs  5.93µs   164247.        NA     20.7  79300    10   482.81ms <NULL>
#> 13 s3s4_oldclass3…  5.57µs  6.04µs   161275.        NA     18.7  77700     9   481.79ms <NULL>
#> 14 s3s4_wrapped_o…   6.3µs  6.87µs   141533.        NA     18.6  68529     9   484.19ms <NULL>
#> 15 s3s4_oldclass5…  6.05µs  6.93µs   140530.        NA     18.1  62011     8   441.26ms <NULL>
#> # ℹ 3 more variables: memory <list>, time <list>, gc <list>

# my_s3only_simple <- s3only_simple(dat)
# my_s3only_choose <- s3only_choose(dat)
# my_s3only_wrapped <- s3only_wrapped(dat)
# my_s4only_contains <- s4only_contains(dat)
# my_s4only_slot <- s4only_slot(dat = dat)
# my_s3s4_oldclass <- s3s4_oldclass(dat)
# my_s3s4_contains <- s3s4_contains(s3s4_oldclass(dat))
# my_s3s4_oldclass2 <- s3s4_oldclass2(dat)
# my_s3s4_oldclass3 <- s3s4_oldclass3(dat)
# my_s3s4_wrapped_oldclass4 <- s3s4_wrapped_oldclass4(dat)
# my_s3s4_oldclass5 <- s3s4_oldclass5(dat)

# bench::mark(
#   my_s3only_simple |> get_value(),
#   my_s3only_choose |> get_value(),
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

#> # A tibble: 11 × 13
#>    expression    min median `itr/sec` mem_alloc `gc/sec`  n_itr  n_gc total_time result memory time
#>    <bch:expr> <bch:> <bch:>     <dbl> <bch:byt>    <dbl>  <int> <dbl>   <bch:tm> <list> <list> <list>
#>  1 get_value…  1.4µs 1.54µs   606332.        NA    15.3  238122     6      393ms <int>  <NULL> <bench_tm>
#>  2 get_value…  1.4µs 1.54µs   601452.        NA    12.6  239562     5      398ms <int>  <NULL> <bench_tm>
#>  3 get_value… 1.54µs 1.72µs   543360.        NA     9.97 217914     4      401ms <int>  <NULL> <bench_tm>
#>  4 get_value… 6.59µs 7.21µs   134237.        NA    10.7   99992     8      745ms <int>  <NULL> <bench_tm>
#>  5 get_value… 1.26µs 1.38µs   684388.        NA    12.5  273113     5      399ms <int>  <NULL> <bench_tm>
#>  6 get_value… 1.35µs 1.48µs   650480.        NA    15.8  287564     7      442ms <int>  <NULL> <bench_tm>
#>  7 get_value… 2.29µs 2.55µs   372607.        NA    14.8  175996     7      472ms <int>  <NULL> <bench_tm>
#>  8 get_value… 2.05µs 2.31µs   414859.        NA    12.9  193636     6      467ms <int>  <NULL> <bench_tm>
#>  9 get_value… 1.43µs 1.57µs   608150.        NA    12.5  242901     5      399ms <int>  <NULL> <bench_tm>
#> 10 get_value… 4.63µs 5.19µs   185160.        NA     9.26  99995     5      540ms <int>  <NULL> <bench_tm>
#> 11 get_value… 2.58µs 2.87µs   333905.        NA    15.1  132874     6      398ms <int>  <NULL> <bench_tm>
#> # ℹ 1 more variable: gc <list>

# bench::mark(
#   my_s3only_simple + 2L,
#   my_s3only_choose + 2L,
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

#>    expression               min  median `itr/sec` mem_alloc `gc/sec` n_itr  n_gc total_time result memory
#>    <bch:expr>          <bch:tm> <bch:t>     <dbl> <bch:byt>    <dbl> <int> <dbl>   <bch:tm> <list> <list>
#>  1 my_s3only_simple +…  13.32µs  14.2µs    68845.        NA     8.95 99987    13      1.45s <NULL> <NULL>
#>  2 my_s3only_choose +…  13.08µs  14.1µs    68974.        NA     8.97 99987    13      1.45s <NULL> <NULL>
#>  3 my_s3only_wrapped …  14.08µs  15.3µs    63200.        NA     8.85 99986    14      1.58s <NULL> <NULL>
#>  4 my_s4only_contains…  96.32µs 102.8µs     9286.        NA     8.83 99905    95     10.76s <NULL> <NULL>
#>  5 my_s4only_slot + 2L  15.43µs  16.9µs    53707.        NA     9.13 99983    17      1.86s <NULL> <NULL>
#>  6 my_s3s4_oldclass +…  13.04µs  14.3µs    61025.        NA     7.93 99987    13      1.64s <NULL> <NULL>
#>  7 my_s3s4_contains +… 108.83µs 116.1µs     8232.        NA     9.56 99884   116     12.13s <NULL> <NULL>
#>  8 my_s3s4_oldclass2 …   10.4µs  11.2µs    87793.        NA    10.5  99988    12      1.14s <NULL> <NULL>
#>  9 my_s3s4_oldclass3 …   9.64µs  10.5µs    93348.        NA     9.34 99990    10      1.07s <NULL> <NULL>
#> 10 my_s3s4_wrapped_ol…   10.6µs  11.3µs    86808.        NA    10.4  99988    12      1.15s <NULL> <NULL>
#> 11 my_s3s4_oldclass5 …  11.34µs  12.1µs    80515.        NA    10.5  99987    13      1.24s <NULL> <NULL>
#> # ℹ 2 more variables: time <list>, gc <list>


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
# my_s3only_choose + 2
# my_s3only_wrapped + 2
# my_s4only_contains + 2 # no error by default
# my_s4only_slot + 2 # nonideal error message by default
# my_s3s4_oldclass + 2
# my_s3s4_contains + 2
# my_s3s4_oldclass2 + 2
# my_s3s4_oldclass3 + 2 # no error by default

# bench::mark(
#   get_value(s3only_simple(1:1000) + 2L),
#   get_value(s3only_choose(1:1000) + 2L),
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

#> # A tibble: 11 × 13
#>    expression               min  median `itr/sec` mem_alloc `gc/sec` n_itr  n_gc total_time result memory
#>    <bch:expr>           <bch:t> <bch:t>     <dbl> <bch:byt>    <dbl> <int> <dbl>   <bch:tm> <list> <list>
#>  1 get_value(s3only_si…  22.3µs  24.4µs    38960.        NA     8.18 99979    21      2.57s <int>  <NULL>
#>  2 get_value(s3only_ch…  22.7µs  24.4µs    37871.        NA     8.33 99978    22      2.64s <int>  <NULL>
#>  3 get_value(s3only_wr…  24.9µs  26.9µs    33363.        NA     8.01 99976    24         3s <int>  <NULL>
#>  4 get_value(s4only_co… 204.8µs 223.3µs     4108.        NA     7.49 99818   182      24.3s <int>  <NULL>
#>  5 get_value(s4only_sl…  39.2µs  43.6µs    19614.        NA     8.24 99958    42       5.1s <int>  <NULL>
#>  6 get_value(s3s4_oldc…  22.6µs  24.6µs    38879.        NA     8.56 99978    22      2.57s <int>  <NULL>
#>  7 get_value(s3s4_cont… 190.1µs 203.3µs     4767.        NA     9.17 99808   192     20.94s <int>  <NULL>
#>  8 get_value(s3s4_oldc…  21.8µs    24µs    36123.        NA     7.95 99978    22      2.77s <int>  <NULL>
#>  9 get_value(s3s4_oldc…  20.6µs  22.4µs    39424.        NA     7.89 99980    20      2.54s <int>  <NULL>
#> 10 get_value(s3s4_wrap…  27.5µs  29.8µs    29195.        NA     7.30 99975    25      3.42s <int>  <NULL>
#> 11 get_value(s3s4_oldc…  23.7µs  26.2µs    33869.        NA     8.13 99976    24      2.95s <int>  <NULL>
#> # ℹ 2 more variables: time <list>, gc <list>

# my_s3only_simple + as.difftime(2, units = "secs")
# my_s3only_choose + as.difftime(2, units = "secs")
# my_s3only_wrapped + as.difftime(2, units = "secs")
# my_s4only_contains + as.difftime(2, units = "secs")
# my_s4only_slot + as.difftime(2, units = "secs")
# my_s3s4_oldclass + as.difftime(2, units = "secs")
# my_s3s4_contains + as.difftime(2, units = "secs")
# my_s3s4_oldclass2 + as.difftime(2, units = "secs")
# my_s3s4_oldclass3 + as.difftime(2, units = "secs")
# my_s3s4_wrapped_oldclass4 + as.difftime(2, units = "secs")
# my_s3s4_oldclass5 + as.difftime(2, units = "secs")
