# Miscellaneous tests

## 'break' in Promise:

quint <- function(arg) {
    sum <- 0
    for (i in 1:5) {
        sum <- sum + 1
	if (i == 3) sum <- sum + arg;
    }
    sum
}

quint(0)
quint(2)
try(quint(break))

## Missing ...

missdots <- function(...) missing(...)
missdots()
missdots(2)

## ALTREP support

# x <- 1:1e10
# stopifnot(length(x) == 1e+10)

# system.time(for (i in 1:1e9) break)

# tools::assertError(y <- x + 1L)

x <- rnorm(1e5)
y <- x + rnorm(1e5)
system.time(lm(y ~ x))

x <- structure(numeric(1e3), class = "foo")
system.time(base::unclass(x))


x <- rnorm(1e7)
system.time(y <- sort(x))
system.time(sort(y))
system.time(anyNA(y))


indx <- seq_along(x)
system.time(anyNA(indx))
system.time(sort(indx))
system.time(sum(as.double(indx)))

x <- 1:1e4
length(x)
head(x)
set.seed(17)
sample(x, 10)
tail(x)

## Reference counting

m <- matrix(1:4, 2)
eval(compiler::compile(quote(m[1,1])))
.Internal(named(m))
.Internal(refcnt(m))
# stopifnot(max(.Internal(named(m)), .Internal(refcnt(m))) == 1)
x <- 1:10
.Internal(refcnt(x))
.Internal(named(x))
stopifnot(max(.Internal(named(x)), .Internal(refcnt(x))) == 65535)

e <- baseenv()
identical(names(e), ls(e, all.names=TRUE, sorted=FALSE))

e <- globalenv()
identical(names(e), names(as.list(e, all.names=TRUE)))


for(e in c(baseenv(), globalenv()))
stopifnot(identical(names(e), ls(e, all.names=TRUE, sorted=FALSE)),
          identical(names(e), names(as.list(e, all.names=TRUE))))

## Non-local returns through a forced promise must restore inline BC frames.
id_bc <- compiler::cmpfun(function(x) x)
inner_bc <- compiler::cmpfun(function(x) {
    on.exit(id_bc(7L))
    x
})
outer_bc <- compiler::cmpfun(function() inner_bc(return(42L)))
stopifnot(identical(outer_bc(), 42L),
          identical(outer_bc(), 42L))

## Deeply nested complex assignments should not recurse through evalseq().
depth <- 20000L
lhs <- as.name("x")
a <- as.name("a")
for (i in seq_len(depth))
    lhs <- call("$", lhs, a)
value <- 0L
for (i in seq_len(depth))
    value <- list(a = value)
env <- new.env()
env$x <- value
invisible(eval(as.call(list(as.name("<-"), lhs, 42L)), env))
value <- env$x
for (i in seq_len(depth))
    value <- value$a
stopifnot(identical(value, 42L))

## Errors in on.exit should unwind inline bytecode calls correctly.
inner_on_exit <- compiler::cmpfun(function() {
    on.exit(stop("inline on.exit error"))
    1L
})
outer_on_exit <- compiler::cmpfun(function() inner_on_exit())
on.exit_error <- tryCatch(outer_on_exit(),
                          error = function(e) conditionMessage(e))
stopifnot(identical(on.exit_error, "inline on.exit error"))
