% File src/library/base/man/allocstats.Rd
% Part of the R package, https://www.R-project.org
% Copyright (C) 2016 and onwards the Rho Project Authors.
% Distributed under GPL 2 or later

\name{.allocstats}
\alias{.allocstats}
\title{Memory Allocation Statistics}
\usage{
.allocstats()
}
\description{
  Reports allocation and deallocation statistics collected by the
  \R memory allocator.
}
\details{
  When allocation statistics are enabled at build time, the statistics
  are grouped into 32 size bins.  The \code{size} column gives the bin
  size in bytes: bins range from 8 to 248 bytes in 8-byte increments,
  with allocations of 256 bytes or more grouped in the final bin.
  Counts accumulate during the \R process and are not reset by this
  function.

  If allocation statistics are not enabled, the function prints a
  message and returns \code{NULL}.
}
\value{
  When allocation statistics are enabled, a data frame with one row per
  size bin and the following columns:
  \describe{
    \item{\code{size}}{The size represented by the bin, in bytes.}
    \item{\code{alloc}}{The number of allocations recorded in the bin.}
    \item{\code{free}}{The number of deallocations recorded in the bin.}
    \item{\code{live}}{The estimated live bytes in the bin, calculated
      as \code{(alloc - free) * size}.}
    \item{\code{percent}}{The percentage of estimated live bytes
      accounted for by the bin.}
  }
}
\seealso{
  \code{\link{Memory}} for \R's memory management and
  \code{\link{gc}} for garbage-collection statistics.
}
\keyword{utilities}
