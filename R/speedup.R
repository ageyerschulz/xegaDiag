

#
# (c) 2026 Andreas Geyer-Schulz
#          Layer: Population-level diagnostics.
#          Package: xegaPopDiag
#
#          Experimental version.

#' Plot theoretical versus observed wall-clock times on 1 to k processors. 
#'
#' @param s  A list of
#'           result objects of \code{xegaRun()} (or \code{xegaReRun()}).
#'           Sorted by the number of cores (1:k) used to generate them.
#' @param epsfile  If \code{epsfile} is \code{FALSE}, then the 
#'                        plot is shown on an X11-device else an epsfile
#'                       with the name of the problem environment is printed.
#' @param filename If specified, overrides filename of epsfile.
#' @param description Additional text.
#' 
#' @return Vector of observed wall-clock times (invisible)
#'
#' @family genetic algorithm visualization
#' @family visualization
#'
#' @examples
#' cat("TODO.\n")
## library(xega)
## a<-xegaRun(Parabola2D)
## xegaPlotPopStats(a)
## \dontrun{xegaPlotPopStats(a, epsfile=TRUE)}
#'
#' @importFrom grDevices postscript
#' @importFrom grDevices dev.off
#' @importFrom graphics  lines
#' @importFrom graphics  mtext
#' @importFrom graphics  text
#' @importFrom graphics  title
#' @export
xegaSpeedUpPlot<-function(s, epsfile=FALSE, filename=NULL, description="")
{
name<-unlist(s[[1]]$solution$name)
cores<-(1:length(s))
observed<-unlist(lapply((1:length(s)), FUN=function(x, y) {y[[x]]$timer$tMainLoop}, y=s))
theoretical<- observed[1]/(1:length(observed))
theo1<-rep(observed[1], length(observed))
theo2<-rep(theoretical[2], length(observed))

if (epsfile)
{
        if (is.null(filename))
        {
        n1<-paste0(name, ".eps", seq="")
        rc<-grDevices::postscript(file=n1)
        }
        else
        {
        rc<-grDevices::postscript(file=filename)
        }
}

miny<-0
maxy<-max(c(theoretical, observed))
plot(cores, theoretical, 
     xlab="Number of Cores", ylab="Time (s)", ylim=c(miny, maxy),
     col="red", lty="solid", type="b", 
     sub=description) 
graphics::lines(cores, observed, col="blue", lty="solid", type="b")
graphics::lines(cores, theo1, col="black", lty="dashed", type="l")
graphics::lines(cores, theo2, col="black", lty="dashed", type="l")
yoffset<-theoretical[1]/100
graphics::text(x=seq_along(cores), y=theoretical+yoffset, labels=round(theoretical,2))
graphics::text(x=seq_along(cores), y=observed+yoffset, labels=round(observed,2))
#### 
xlen<-6
tv<-c("Theoretical", "Observed")
cv<-c("red", "blue")
pv<-floor(xlen*cumsum(c((1/6),rep((1/3), 1))))
graphics::mtext(tv, col=cv, at=pv)


graphics::title(paste(name,": Plot of Theoretical (red) versus Observed Wall Clock Time", seq=""))

if (epsfile)
{
     rc<-grDevices::dev.off()
}

return(invisible(observed))
}

