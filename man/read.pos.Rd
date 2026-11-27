\encoding{UTF-8}
\name{read.pos}
\alias{read.pos}
\title{ Read CooRecorder Coordinate Files }
\description{
  Reads CooRecorder \code{.pos} files, one file or a directory of them, and
  returns the ring widths along with the earlywood and latewood widths,
  distance to pith, comments and point coordinates that the files hold.
}
\usage{
read.pos(path)
}
\arguments{
  \item{path}{ a \code{character} vector of \code{.pos} files and/or
    directories. Directories are searched recursively for files ending in
    \code{.pos}. }
}
\details{
  CooRecorder (Cybis Elektronik & Data AB) saves a measured path as a
  \code{.pos} file holding the x,y position, in millimeters, of each ring
  boundary from the bark inward. \code{read.pos} takes each ring width as
  the length of the path between two neighboring boundaries. The widths are
  at full precision. A Tucson file exported from CDendro rounds them to
  0.01 or 0.001 mm and drops the rest of the file's contents.

  Each file is one series, named after the file without its extension.
  Duplicate names are made unique with \code{\link{make.unique}} and a
  warning.

  \subsection{Dates}{
    The outermost boundary is the outer edge of the ring dated by the file's
    \code{DATED} line, and years count inward. A file with no \code{DATED}
    line gets relative years, with the outermost ring at 0 and earlier rings
    negative. Those series are returned in \code{floating}, apart from the
    dated series in \code{rwl}, so that relative and calendar years do not
    share an axis. CooRecorder can store an outer date that was not
    intended, and nothing in the file tells it apart from a deliberate one.
    Check the dates, for example with \code{\link{seg.plot}} or
    \code{\link{rwl.check}}.
  }

  \subsection{Points}{
    A point line prefixed with \code{D} is a seasonwood (\code{W}) point, or
    a crack (gap) point when its label contains \code{gap} or \code{\%}.
    A line with two coordinate pairs is a multipoint, where the path jumps
    from one line of measurement to another; the jump is not counted as
    growth. A point labeled \code{#ZEROn} is repeated \code{n} times, giving
    \code{n} rings of width zero (locally absent rings).

    A crack is measured around rather than through. The segment from the
    last boundary to the first gap point is kept and the segments between
    gap points are dropped. After a single gap point, the segment leaving it
    is dropped. A width can therefore differ slightly from the CDendro export
    for a ring with a marked crack.

    Where a ring has a seasonwood point, the part of the path outside it is
    latewood and the part inside it is earlywood, so earlywood plus latewood
    equals the ring width. A ring with more than one seasonwood point gets
    \code{NA} earlywood and latewood, with a warning.
  }

  \subsection{Files that are not read}{
    A file is skipped, with the reason recorded in \code{not.read}, when it
    does not start with \code{#DENDRO}; was written by a CooRecorder older
    than 7.8, the first version to record the pith position; does not mark
    its coordinates as millimeters, or has a \code{SCALE} other than 1, since
    the unit of its widths is then unknown; has a line in the coordinate
    block that cannot be parsed, since a skipped boundary would merge two
    rings and shift every date inside it; or has fewer than two boundaries.
    One bad file does not stop the others from being read. If no file can
    be read the function stops.
  }

  \subsection{Point order}{
    CooRecorder can save points out of order, which makes that series'
    widths wrong. \code{read.pos} does not try to detect this in general.
    It does warn when seasonwood or crack points follow the innermost ring
    boundary, a common sign of it: those points belong to no ring and are
    dropped. In the rings they came from, earlywood and latewood are then
    missing, and a crack is measured through it. Plotting
    \code{coords} (\code{y} against \code{x} for one series) shows whether
    the points step cleanly along the core.
  }
}
\value{
  A \code{list} with these elements.
  \item{rwl}{ ring widths (mm) of the dated series, an object of class
    \code{c("rwl", "data.frame")}, or \code{NULL} if no file is dated. }
  \item{ew, lw}{ earlywood and latewood widths, in the same form, for the
    dated series with seasonwood points, or \code{NULL}. Rings with no
    seasonwood point are \code{NA}. }
  \item{floating}{ ring widths of the undated series, with relative years,
    or \code{NULL}. }
  \item{info}{ a \code{data.frame} with one row per series read:
    \code{series}, \code{file}, \code{dated}, \code{first} and
    \code{last} year, \code{n.rings}, \code{d2pith} (straight-line distance
    from the innermost point to the pith position, mm), \code{d2pith.file},
    \code{yrs.to.pith.file} and \code{radius.file} (the values CooRecorder
    wrote), \code{radius} (the summed widths plus \code{d2pith}),
    \code{seasonwood}, \code{comment} and \code{coo.version}. }
  \item{coords}{ a \code{data.frame} of every point in file order:
    \code{series}, \code{x}, \code{y}, \code{type} (\code{"reg"},
    \code{"multi1"}, \code{"multi2"}, \code{"W"} or \code{"gap"}),
    \code{label} and \code{year}. }
  \item{not.read}{ a \code{data.frame} of the files that were not read,
    with columns \code{file} and \code{reason}. }
}
\author{ Andy Bunn. Ported from \code{read_pos} in dplPy by Kevin
  Anchukaitis, which was modeled on \code{read_pos} in the modendro package
  by Colin Maher. }
\seealso{ \code{\link{yrs.to.pith}}, \code{\link{read.rwl}},
  \code{\link{xdate.floater}}, \code{\link{rcs}} }
\examples{
## Simulate a core with known widths, write it as a .pos file, read it back.
set.seed(42)
w <- round(rlnorm(30, meanlog = log(0.8), sdlog = 0.3), 3)
## boundaries from the bark inward, along a path tilted 3:4
x <- 10 + 0.8 * c(0, cumsum(w))
y <- 5 + 0.6 * c(0, cumsum(w))
pith <- c(x[31] + 1.2, y[31] + 0.9)    # 1.5 mm further along the path
pos <- c("#DENDRO (Cybis Dendro program compatible format)",
         "#DPI 2400.0",
         "#All coordinates in millimeters (mm)",
         "SCALE 1",
         "#C DATED 2020",
         sprintf("#C PithCoordinates=\%.4f,\%.4f; DistanceToPith=1.5;",
                 pith[1], pith[2]),
         "#C CooRecorder=9.8.1;",
         sprintf("\%.4f,\%.4f", x, y))
d <- tempfile()
dir.create(d)
writeLines(pos, file.path(d, "SIM01A.pos"))
p <- read.pos(d)
## the planted widths come back, outermost (2020) first in w
all.equal(rev(p$rwl$SIM01A), w)
p$info[, c("series", "first", "last", "d2pith")]
}
\keyword{ IO }
