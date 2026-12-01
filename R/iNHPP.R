################################################################################
#  iNHPP - Inversion Visualization Function for a Non-Homogeneous Poisson Process
# ------------------------------------------------------------------------------
#  The iNHPP R function visualizes the generation of event times from a
#  non-homogeneous Poisson process (NHPP) by inversion of the cumulative
#  intensity function.  Event times of a unit-rate Poisson process (the
#  cumulative sums of Exp(1) variates) are mapped through the inverse of the
#  cumulative intensity function (dashed lines across the CIF).  Optionally,
#  several realizations are generated and their empirical cumulative intensity
#  functions are displayed against the cumulative intensity function.
#
#  Based on a starter implementation by Larry Leemis.
# ------------------------------------------------------------------------------
#' Visualization of Non-Homogeneous Poisson Process Generation by Inversion
#'
#' @description
#'  Generates one or more realizations of a non-homogeneous Poisson process
#'  (NHPP) with a piecewise-linear intensity function by inversion of the
#'  cumulative intensity function.  Optionally graphs the intensity function
#'  and the generated event times, the inversion of the event times of a
#'  unit-rate Poisson process across the cumulative intensity function, and the
#'  stair-step empirical cumulative intensity function of each realization 
#'  versus the cumulative intensity function.
#'
#' @param intensityFcn
#'  a \code{data.frame} of two columns, the first giving times and the second
#'  giving the corresponding rates, that define a piecewise-linear intensity
#'  function (the intensity function is linear between consecutive rows).
#'  The times must be strictly increasing, the first time sets the left end of
#'  the time axis (e.g., use 8 for 8:00 am), and the last time sets the right
#'  end.  The rates must be non-negative, with at least one positive rate.  
#'  Between 2 and 25 rows are allowed (e.g., 2 rows with equal rates for a 
#'  constant rate; 8 rows for seven distinct periods within a day).  The default 
#'  is a trapezoid, with rate rising from 0 to 2 over the first two time units,
#'  remaining at 2 for the next two, and falling back to 0 over the final two.
#' @param numRealizations
#'  number of realizations of the process to generate.  When plotting
#'  (\code{plot = TRUE}), from 1 to 5; when not plotting
#'  (\code{plot = FALSE}), any positive integer.  Each
#'  realization is generated in turn; the top two plots (see below) show only
#'  the most recent realization, while the bottom plot accumulates all of them:
#'  the most recent in \code{sampleColor} using a thicker line, and each of the
#'  earlier realizations in a different color.
#' @param seed
#'  initial seed to the random number generator (NA uses current state of
#'  random number generator; NULL seeds using system clock)
#' @param plot
#'  logical; if \code{TRUE} (default), one or more plots will appear
#'  (see parameters below); otherwise no plots appear
#' @param showIF
#'  logical; if \code{TRUE} (default), the plot of the intensity function (and
#'  the event times of the current realization) appears
#' @param showInversion
#'  logical; if \code{TRUE} (default), the plot of the inversion of the unit-rate
#'  Poisson process event times across the cumulative intensity function
#'  appears
#' @param showRealization
#'  logical; if \code{TRUE} (default), the plot of the stair-step realization(s)
#'  against the cumulative intensity function appears
#' @param show
#'  octal number (0-7) indicating plots to display;  4: intensity function,
#'  2: inversion, 1: realization(s); sum for desired combination.  When given
#'  as a number, supersedes the individual \code{show...} parameters.
#' @param maxInvPlotted
#'  number of inversions to plot across the cumulative intensity function
#'  before switching to plotting only quartile lines (plus the most recent
#'  inversion); the points are always plotted
#' @param plotDelay
#'  a positive numeric value indicating seconds between plots.
#'  A value of -1 enters 'interactive' mode, where the state will pause
#'  for user input at each step.  A value of 0 (default) will display only the
#'  final end-of-simulation plot.
#' @param sampleColor
#'  color used to display the generated event times and the current
#'  realization.  (Earlier realizations in the bottom plot are drawn in other
#'  colors, chosen from a colorblind-friendly set to differ from
#'  \code{sampleColor}.)
#' @param populationColor
#'  color used to display the intensity function and cumulative intensity
#'  function
#' @param showTitle
#'  logical; if \code{TRUE} (default), displays a title in the first of any
#'  displayed plots
#' @param respectLayout
#'  logical; if \code{TRUE}, respects existing settings for device layout;
#'  default is \code{FALSE}
#' @param restorePar
#'  logical; if \code{TRUE} (default), restores user's previous par settings on
#'  function exit
#' @param ...
#'  possible additional arguments.  Currently, additional arguments are not
#'  considered.
#'
#' @returns
#'  If \code{numRealizations = 1}, a vector of the generated event times.  If
#'  \code{numRealizations > 1}, a list of vectors of event times, one for each
#'  realization.  Event times are in the units of the times given in
#'  \code{intensityFcn} (not shifted to begin at zero).
#'
#' @details
#'  Let \eqn{\lambda(t)}{lambda(t)} be the intensity function and
#'  \eqn{\Lambda(t)}{Lambda(t)} the cumulative intensity function, the integral
#'  of \eqn{\lambda}{lambda} from the first time in \code{intensityFcn} to
#'  \eqn{t}.  Event times
#'  \eqn{T_1 < T_2 < \cdots}{T_1 < T_2 < ...} of the non-homogeneous Poisson
#'  process are generated by
#'  \enumerate{
#'    \item generating the event times
#'        \eqn{E_i = E_{i-1} + e_i}{E_i = E_(i-1) + e_i}, \eqn{E_0 = 0},
#'        of a unit-rate Poisson process, where the \eqn{e_i} are
#'        independent Exp(1) variates, until \eqn{E_i} exceeds
#'        \eqn{\Lambda}{Lambda} evaluated at the last time in
#'        \code{intensityFcn}, and
#'    \item inverting each of these across the cumulative intensity function,
#'        \eqn{T_i = \Lambda^{-1}(E_i)}{T_i = Lambda^(-1)(E_i)}.
#'  }
#'  Because \code{intensityFcn} is piecewise linear, \eqn{\Lambda}{Lambda} is
#'  piecewise quadratic and its inverse is computed exactly.
#'
#'  When all of the graphics are requested,
#'  \itemize{
#'    \item the first graph shows the intensity function (with small black dots
#'        at the points defining it) and the event times of the current
#'        realization as dots (of \code{sampleColor}) along the horizontal axis,
#'    \item the second graph illustrates the inversion technique by
#'        graphing the cumulative intensity function and the transformation of
#'        the unit-rate Poisson process event times (left vertical axis) to the
#'        event times of the non-homogeneous Poisson process (horizontal axis)
#'        for the current realization, and
#'    \item the third graph shows the stair-step ECIF of each realization (the 
#'        current realization in the chosen sample color) against the CIF, with
#'        the event times of each realization as dots of the same color along
#'        the horizontal axis.
#'  }
#'  The subtitle gives the expected number of events (the area under the
#'  intensity function) and, for the current realization, the number of events
#'  realized so far out of the total number realized.
#'  All aspects of the generated realizations are output in red by default,
#'  which can be changed by specifying \code{sampleColor}.  The intensity
#'  function and the cumulative intensity function are output in gray by
#'  default, which can be changed by specifying \code{populationColor}.
#'
#'  There are three modes for visualizing the generation of the event times:
#'  \itemize{
#'    \item interactive advance (\code{plotDelay = -1}), where pressing the
#'        'ENTER' key advances to the next event time,
#'        typing 'j #' jumps ahead to step #,
#'        typing 'q' quits immediately,
#'        and typing 'e' proceeds to the end;
#'    \item automatic advance (\code{plotDelay} > 0); or
#'    \item final visualization only (\code{plotDelay = 0}).
#'  }
#'  Each step is one event time; the step number counts the event times
#'  across all realizations.
#'  The expected number of event times, and hence the typical number of steps,
#'  is the area under the intensity function (between its first and last
#'  times).
#'
#' @keywords hplot dynamic
#'
#' @concept non-homogeneous Poisson process
#' @concept random variate generation
#'
#' @importFrom grDevices dev.hold dev.flush dev.list dev.new adjustcolor
#' @importFrom stats quantile
#'
#' @author
#'    Barry Lawson (\email{blawson@@richmond.edu}), \cr
#'    Larry Leemis (\email{leemis@@math.wm.edu}), \cr
#'    Raghu Pasupathy (\email{pasupath@@purdue.edu})
#'
#' @seealso \code{\link{thinning}}, \code{\link{vexp}}
#'
#' @examples
#'  # default trapezoidal intensity function; one realization
#'  iNHPP(seed = 8675309)
#'
#'  # several realizations
#'  iNHPP(numRealizations = 5, seed = 8675309)
#'
#'  # constant rate of 3 over 10 time units, with only the bottom two plots
#'  iNHPP(data.frame(x = c(0, 10), y = c(3, 3)), seed = 8675309, show = 3)
#'
#'  # Seven different periods (eight points) across a day beginning at 8 am,
#'  # with no arrivals between 2 pm and 4 pm.  Generate three realizations,
#'  # first plotting only and then saving the times without plotting.
#'  day <- data.frame(x = c(8, 10, 12, 14, 16, 18, 20, 22),
#'                    y = c(1,  4,  2,  0,  0,  6,  3,  1))
#'  invisible(iNHPP(day, numRealizations = 3, seed = 8675309))
#'  times <- iNHPP(day, numRealizations = 3, seed = 8675309, plot = FALSE)
#'
#'  # many realizations without plotting (no limit on the number): a histogram
#'  # of all the event times has the shape of the intensity function (here,
#'  # scaled by the area under it, 8)
#'  times <- unlist(iNHPP(numRealizations = 1000, seed = 8675309, plot = FALSE))
#'  hist(times, breaks = seq(0, 6, by = 0.25), freq = FALSE, main = "", las = 1)
#'  lines(c(0, 2, 4, 6), c(0, 2, 2, 0) / 8, lwd = 2, col = "red3")
#'
#' @export
################################################################################
iNHPP <- function(intensityFcn    = data.frame(x = c(0, 2, 4, 6),
                                               y = c(0, 2, 2, 0)),
                  numRealizations = 1,
                  seed            = NA,
                  plot            = TRUE,
                  showIF          = TRUE,
                  showInversion   = TRUE,
                  showRealization = TRUE,
                  show            = NULL,
                  maxInvPlotted   = 50,
                  plotDelay       = 0,
                  sampleColor     = "red3",
                  populationColor = "grey",
                  showTitle       = TRUE,
                  respectLayout   = FALSE,
                  restorePar      = TRUE,
                  ...)
{
    #############################################################################
    # Check parameters
    #############################################################################
    extraArgs <- list(...)
    if (length(extraArgs) > 0) {
        extraNames <- names(extraArgs)
        stop(paste("Unknown argument '",
                   if (is.null(extraNames) || extraNames[1] == "") "(unnamed)"
                   else extraNames[1], "'", sep = ""), call. = FALSE)
    }

    # limits: points defining the intensity function, and realizations (the
    # current realization is drawn in sampleColor, and each earlier one in its
    # own color)
    maxIntensityPoints <- 25
    maxRealizations    <- 5

    pwl <- MakePWLIntensity(intensityFcn, maxIntensityPoints)  # validates too

    checkVal(plot,            "l")
    checkVal(numRealizations, "i", min = 1)
    if (plot && numRealizations > maxRealizations)
        stop("'numRealizations' must be at most ", maxRealizations,
             " when plot = TRUE (use plot = FALSE to generate more)",
             call. = FALSE)
    checkVal(seed, "i", min = 1, na = TRUE, null = TRUE)
    checkVal(showIF,          "l")
    checkVal(showInversion,   "l")
    checkVal(showRealization, "l")
    checkVal(maxInvPlotted,   "i", minex = 2)

    if (!isValNum(plotDelay) || (plotDelay < 0 && plotDelay != -1))
        stop("'plotDelay' must be a numeric value (in secs) >= 0 or -1")
    if (plotDelay > 5)
        message("'plotDelay' of ", plotDelay,
                "s may give undesirably long time between plots")

    if (!is.color(c(sampleColor)))     stop("'sampleColor' must be a valid color")
    if (!is.color(c(populationColor))) stop("'populationColor' must be a valid color")

    checkVal(showTitle,     "l")
    checkVal(respectLayout, "l")
    checkVal(restorePar,    "l")

    # parse show as appropriate (a numeric show supersedes the individual flags)
    showResults <- ParseShow(
        showBools = c(showIF, showInversion, showRealization),
        show      = show
    )
    showIF          <- showResults[1]
    showInversion   <- showResults[2]
    showRealization <- showResults[3]

    #############################################################################
    # Set seed, then generate all realizations up front (as the i* functions do
    # with u); each event time of the unit-rate Poisson process is the previous
    # plus an Exp(1) variate from stream 1, until exceeding Lambda(last time)
    #############################################################################
    # if seed == NULL, use system-generated seed a la base::set.seed;
    # if seed == NA, use the most recent state of the generator;
    # otherwise, set the seed with the given (integer) value of 'seed'
    if (is.null(seed) || is.numeric(seed))  simEd::set.seed(seed)

    total <- pwl$total   # Lambda evaluated at the last time
    Es    <- vector("list", numRealizations)  # unit-rate event times
    Ts    <- vector("list", numRealizations)  # NHPP event times
    for (r in 1:numRealizations)
    {
        E    <- rep(NA_real_, max(16, ceiling(total + 4 * sqrt(total))))
        n    <- 0
        last <- 0
        repeat {
            last <- last + vexp(1, rate = 1, stream = 1)
            if (last > total)  break
            n <- n + 1
            if (n > length(E))  E <- resize(E)
            E[n] <- last
        }
        Es[[r]] <- E[seq_len(n)]
        Ts[[r]] <- if (n > 0)  pwl$LambdaInv(Es[[r]])  else  numeric(0)
    }
    N <- sapply(Ts, length)   # number of events in each realization

    # event times to return, optionally truncated at realization rLast, with
    # that realization truncated to its first jLast events
    BuildResult <- function(rLast = numRealizations, jLast = N[numRealizations])
    {
        out <- Ts[seq_len(rLast)]
        out[[rLast]] <- out[[rLast]][seq_len(jLast)]
        if (numRealizations == 1)  return(out[[1]])  else  return(out)
    }

    if (plot == FALSE)  return(BuildResult())

    if (showIF == FALSE && showInversion == FALSE && showRealization == FALSE) {
        warning(paste("ignoring plot since showIF, showInversion, and",
                      "showRealization are all FALSE"), immediate. = TRUE)
        return(BuildResult())
    }

    #############################################################################
    # Handles plotting initial setup
    #############################################################################
    if (is.null(dev.list()))  dev.new(width = 5, height = 6)

    if (restorePar) {
        oldpar <- par(no.readonly = TRUE)  # save current par settings
        on.exit(par(oldpar))
    }

    fromX    <- pwl$x[1]
    toX      <- pwl$x[length(pwl$x)]
    tGrid    <- sort(unique(c(seq(fromX, toX, length.out = 1001), pwl$x)))
    cifGrid  <- pwl$Lambda(tGrid)
    ifYMax   <- 1.2 * max(pwl$y)           # headroom for the title/subtitle
    # tops of the vertical axes: the CIF must never be cut off, so for the
    # inversion plot, the top is the larger of the largest unit-rate event time
    # (E value) generated and the top of the CIF; every E kept is at most the top
    # of the CIF (Lambda at the last time), so this is the top of the CIF.  For
    # the realization plot, it is the larger of the top of the CIF and the
    # tallest stair step (the largest number of events in any realization).
    invYMax  <- total
    realYMax <- max(N, total)
    uXLoc    <- fromX - (0.02 * (toX - fromX))   # location of the E points

    # colors of the previous realizations in the realization plot, chosen to
    # differ from sampleColor
    prevColors <- PreviousRealizationColors(sampleColor, maxRealizations - 1)

    # steps: one per event time (a realization with no events is one step)
    stepsPer   <- pmax(N, 1)
    cumSteps   <- cumsum(stepsPer)
    totalSteps <- sum(stepsPer)

    # step k is the j-th event of realization r (j = 0 if realization is empty)
    Locate <- function(k)
    {
        r <- which(k <= cumSteps)[1]
        j <- k - (cumSteps[r] - stepsPer[r])
        return(list(r = r, j = min(j, N[r])))
    }

    if (plotDelay != 0 && totalSteps > 500)
        message("This will take ", totalSteps, " steps; in interactive mode, ",
                "use 'j #' to jump ahead or 'e' to proceed to the end.")

    numPlotsToShow <- sum(showIF, showInversion, showRealization)

    # try to respect user's previously defined par(mfrow) or par(mfcol) if
    # sufficient to show all plots; if not, display a warning message
    userPlots <- prod(par("mfrow"))
    if (respectLayout) {
        if (userPlots < numPlotsToShow)
            warning(paste(
              'Cannot display the requested ', numPlotsToShow,
              ' plots simultaneously because layout is set for ', userPlots,
              ' plot', if (userPlots > 1) 's. ' else '. ',
              'Please use \'par\' to set layout appropriately, e.g., ',
              'par(mfrow = c(', numPlotsToShow, ', 1)) or ',
              'par(mfcol = c(1, ', numPlotsToShow, ')).', sep = ""),
              immediate. = TRUE)
    } else {
        par(mfrow = c(numPlotsToShow, 1))
    }

    # set default margins for plots
    botMar <- if (numPlotsToShow > 1) 4.1 else 5.1
    par(mar = c(botMar, 4.1, 2.1, 1.5))

    plot_cex <- par("cex")  # R automatically lowers if three plots...

    # keep track of the row we are plotting in, since the user can specify any
    # mix of the three plots
    plottingRow <- 1

    pauseData <- NULL   # list used in step-by-step progress through viz

    # sizes and colors for the points and lines for the current realization
    # (scaled by the number of events, as in the i* functions)
    Aesthetics <- function(r, col = sampleColor)
    {
        nr <- N[r]
        return(list(
            colorTrans   = grDevices::adjustcolor(col,
                               alpha.f = 0.5 * max(0.5, (1 - nr/(nr + 1000)))),
            colorOutline = col,
            pointCex     = if (nr <= 50) 0.8 else 0.8 - (log10(nr / 10) / 10)
        ))
    }

    #############################################################################
    # Adds left and bottom axes + labels; also adds the title and subtitle if
    # this is the topmost plot
    #############################################################################
    DrawPlotAxes <- function(xtext = "", ytext = "", subtitle = "",
                             topShift = 0)
    {
        # draw our own axes (R's pretty() sometimes gives a min tick or max tick
        # value that is outside the plotted bounds)
        axis(2, las = 1)
        mtext(ytext, side = 2, line = 2.5, cex = plot_cex)

        ticks    <- par("xaxp")
        tickVals <- seq(ticks[1], ticks[2], by = (ticks[2] - ticks[1])/ticks[3])
        tol      <- 1e-8 * (toX - fromX)
        tickVals <- tickVals[tickVals >= fromX - tol & tickVals <= toX + tol]

        # overlay horiz axis with ticks but no line, and a 2nd axis with line
        # but no ticks, extending thru the min/max time
        axis(1, at = tickVals, lwd = 0, lwd.ticks = 1, labels = TRUE)
        axis(1, at = c(fromX, toX), labels = FALSE, tcl = 0)

        mtext(xtext, side = 1, line = 2, cex = plot_cex)

        # display the title if this is the topmost plot
        if (plottingRow == 1 && showTitle) {
            # topShift moves the title and subtitle up (extra top margin)
            title("Non-Homogeneous Poisson Process", line = 1 + topShift,
                  cex.main = 0.975)
            mtext_cex <- if (numPlotsToShow == 3) 0.65 else 1
            mtext(bquote(bold(.(subtitle))), cex = mtext_cex,
                  line = -0.25 + topShift)
        }

        # update which plottingRow we are sitting on, keeping min value @ 1
        plottingRow <<- (plottingRow %% numPlotsToShow) + 1
    }

    #############################################################################
    # Top plot: the intensity function, with the event times of realization r
    # (the first j of them) along the horizontal axis
    #############################################################################
    PlotIF <- function(r, j, subtitle)
    {
        aes <- Aesthetics(r)
        plot(NA, NA, xlim = c(fromX, toX), ylim = c(0, ifYMax),
             xlab = "", ylab = "", xaxt = "n", yaxt = "n", bty = "n", las = 1)

        lines(pwl$x, pwl$y, lwd = 2, col = populationColor)

        # small black dots at the points defining the intensity function
        points(pwl$x, pwl$y, pch = 20, cex = 0.7, col = "black")

        if (j > 0)
            DrawPoint(Ts[[r]][1:j], 0, col = aes$colorTrans,
                      bg = aes$colorOutline, cex = aes$pointCex)

        DrawPlotAxes(xtext = "t", ytext = expression(lambda(t)),
                     subtitle = subtitle)
    }

    #############################################################################
    # Middle plot: the cumulative intensity function, with the inversion of the
    # unit-rate Poisson process event times of realization r (the first j)
    #############################################################################
    PlotInversion <- function(r, j, subtitle)
    {
        aes <- Aesthetics(r)

        # if this is the first plot shown, the title and subtitle are above it,
        # so add some top margin (and move the title up) to leave room for the
        # E -> t label between them and the plot
        topShift <- if (plottingRow == 1 && showTitle) 1.4 else 0
        if (topShift > 0) {
            oldMar <- par("mar")
            par(mar = oldMar + c(0, 0, topShift, 0))
            on.exit(par(mar = oldMar), add = TRUE)
        }

        plot(NA, NA, xlim = c(fromX, toX), ylim = c(0, invYMax),
             xlab = "", ylab = "", xaxt = "n", yaxt = "n", bty = "n", las = 1)

        lwd <- 2
        lines(tGrid, cifGrid, lwd = lwd, col = populationColor)

        if (j > 0)
        {
            E <- Es[[r]][1:j]
            Tt <- Ts[[r]][1:j]

            # the points on the left axis (E) and horizontal axis (T)
            DrawPoint(uXLoc, E, col = aes$colorTrans, bg = aes$colorOutline,
                      cex = aes$pointCex)
            DrawPoint(Tt, 0, col = aes$colorTrans, bg = aes$colorOutline,
                      cex = aes$pointCex)

            if (j <= maxInvPlotted) {
                # all inversions: dashed segment from E to the CIF, then CIF down
                segments(uXLoc, E,  Tt, E, lty = "dashed", col = aes$colorTrans)
                segments(Tt,    E,  Tt, 0, lty = "dashed", col = aes$colorTrans)
            } else {
                # too many inversions to plot; quartile lines plus the latest
                qE <- unname(quantile(E, seq(0, 1, 0.25)))
                qT <- pwl$LambdaInv(qE)
                segments(uXLoc, qE, qT, qE, lty = "dashed", lwd = 1.5, col = "gray50")
                segments(qT,    qE, qT, 0,  lty = "dashed", lwd = 1.5, col = "gray50")
                segments(uXLoc, E[j], Tt[j], E[j], lty = "dashed", col = aes$colorTrans)
                segments(Tt[j], E[j], Tt[j], 0,    lty = "dashed", col = aes$colorTrans)
            }

            # when stepping, label the most recent inversion
            if (pauseData$plotDelay != 0)
            {
                # centered over the dropped vertical line (kept within the
                # plotted range, and clear of the "E" on the left axis), just
                # above the CIF across the full width of the label (the CIF
                # is nondecreasing, so its value at the right end of the
                # label), on a white background; this may extend into the
                # margin above the plot
                lab    <- paste(round(E[j], 3), sym$arrow, round(Tt[j], 3))
                labCex <- ScaleFont(15)
                usr    <- par("usr")
                halfW  <- strwidth(lab, cex = labCex) / 2
                padX   <- 0.01 * (usr[2] - usr[1])
                padY   <- 0.005 * (usr[4] - usr[3])
                leftLim <- usr[1] + strwidth("E") + 2 * padX + halfW
                xc     <- min(max(Tt[j], leftLim), usr[2] - halfW - padX)
                yb     <- max(pwl$Lambda(min(xc + halfW + padX, toX)),
                              E[j] + 0.06 * (usr[4] - usr[3])) +
                          0.02 * (usr[4] - usr[3])
                rect(xc - halfW - padX, yb - padY,
                     xc + halfW + padX,
                     yb + strheight(lab, cex = labCex) + padY,
                     col = "white", border = NA, xpd = NA)
                text(xc, yb, lab, adj = c(0.5, 0), col = sampleColor,
                     cex = labCex, xpd = NA)
            }
        }

        # redraw the CIF back over top of the dashed inversion lines
        lines(tGrid, cifGrid, lwd = lwd,
              col = grDevices::adjustcolor(populationColor, 1, 0.9, 0.9, 0.9))

        DrawPlotAxes(xtext = "t", ytext = expression(Lambda(t)),
                     subtitle = subtitle, topShift = topShift)

        # label the E values, above the topmost E point
        if (j > 0)
            text(uXLoc, max(Es[[r]][1:j]), "E", pos = 3, xpd = NA)
    }

    #############################################################################
    # Bottom plot: the stair-step realizations against the cumulative intensity
    # function; realizations 1,...,r-1 are complete, and realization r has its
    # first j events
    #############################################################################
    PlotRealization <- function(r, j, subtitle)
    {
        aes <- Aesthetics(r)
        plot(NA, NA, xlim = c(fromX, toX), ylim = c(0, realYMax),
             xlab = "", ylab = "", xaxt = "n", yaxt = "n", bty = "n", las = 1)

        # the CIF, wide in the population color with dashed black over top
        lines(tGrid, cifGrid, lwd = 8, col = populationColor)
        lines(tGrid, cifGrid, lwd = 1, col = "black", lty = "dashed")

        # a stair step through the first jj events; extended to the right end
        # of the axis if the realization is complete
        DrawStair <- function(q, jj, col, lwd)
        {
            xs <- c(fromX, Ts[[q]][seq_len(jj)])
            ys <- 0:jj
            if (jj == N[q]) {
                xs <- c(xs, toX)
                ys <- c(ys, jj)
            }
            lines(xs, ys, type = "s", lwd = lwd, col = col)
        }

        # previous realizations are thinner, each in its own color, with its
        # event times as dots along the horizontal axis in that color
        if (r > 1)
            for (q in 1:(r - 1)) {
                DrawStair(q, N[q], prevColors[q], 2)
                aq <- Aesthetics(q, prevColors[q])
                if (N[q] > 0)
                    DrawPoint(Ts[[q]], 0, col = aq$colorTrans,
                              bg = aq$colorOutline, cex = aq$pointCex)
            }

        # the current realization (the one shown in the top two plots) is
        # always thick and in sampleColor
        DrawStair(r, j, sampleColor, 3)
        if (j > 0)
            DrawPoint(Ts[[r]][1:j], 0, col = aes$colorTrans,
                      bg = aes$colorOutline, cex = aes$pointCex)

        DrawPlotAxes(xtext = "t", ytext = expression(Lambda(t) * ", " * N(t)),
                     subtitle = subtitle)
    }

    #############################################################################
    # Handle plotting of all requested figures for step k
    #############################################################################
    PlotFigures <- function(k, forceDraw = FALSE)
    {
        if (pauseData$plotDelay ==  0 && !forceDraw) return()
        if (pauseData$plotDelay == -2) return()

        loc <- Locate(k)

        # the expected number of events is the area under the intensity function
        subtitle <- paste0(
            if (numRealizations > 1) paste0("realization ", loc$r, " of ",
                                            numRealizations, ":   ") else "",
            "expected events: ", round(total, 2),
            "   realized events: ", loc$j, " of ", N[loc$r])

        plottingRow <<- 1
        if (showIF)          PlotIF(loc$r, loc$j, subtitle)
        if (showInversion)   PlotInversion(loc$r, loc$j, subtitle)
        if (showRealization) PlotRealization(loc$r, loc$j, subtitle)
    }

    #############################################################################
    # Pausing: handles delay between plots and user input
    #############################################################################
    viewLatestInversion <- function(k)
    {
        loc <- Locate(k)
        if (loc$j > 0)
            message("\t",
                if (numRealizations > 1) paste0("Realization ", loc$r, ": ") else "",
                "Mapped E = ", format(round(Es[[loc$r]][loc$j], 3), nsmall = 3),
                " ", sym$arrow, "  t = ",
                format(round(Ts[[loc$r]][loc$j], 3), nsmall = 3))
    }

    pauseData <- SetPausePlot(
        plotDelay      = plotDelay,
        prompt         = "Hit 'ENTER' to proceed, 'q' to quit, or 'h' for help/more options: ",
        viewCommand    = c("latest"),
        viewNumArgs    = c(0),   # no args required for 'latest', but want to use currStep
        viewInstruct   = c("'latest'          = displays value of latest inversion"),
        viewFunction   = list("1" = function(i_) viewLatestInversion(i_))
    )

    PauseCurrPlot <- function(pauseData, progress)
    {
        # each step for jumping corresponds to one while loop iteration
        pauseData$isJumpStep <- TRUE

        # no query after the final step: nothing remains to advance to
        pauseData$endOfSim <- (progress >= totalSteps)
        updatedPauseData <- PausePlot(
            pauseData = pauseData,    # list
            currStep  = progress,     # integer
            maxSteps  = totalSteps    # integer
        )
        return(updatedPauseData)
    }

    #############################################################################
    # Step through the generation, plotting as appropriate
    #############################################################################

    # NB: we choose to allow plotDelay == 0 to enter the loop so that
    # compPlot.R:PausePlot can display a progress bar

    i <- 1
    while (i <= totalSteps)   # use while loop to facilitate jumping below
    {
        PlotFigures(i)

        # potentially wait for user input
        pauseData <- PauseCurrPlot(pauseData, i)

        if (pauseData$menuChoice == "q") {
            # quit immediately
            break
        } else if (pauseData$menuChoice == "e") {
            # progress to end w/o plotting until the end
            i <- totalSteps
            break
        } else if (pauseData$menuChoice == "j") {
            # jump ahead w/o plotting until jump stop; because the event times
            # are already generated, just advance i
            i <- pauseData$jumpTo
            pauseData$plotDelay <- -1 # back to interactive
            pauseData$jumpComplete <- TRUE
        } else {
            # typical step
            i <- i + 1
        }
    }

    # if user entered "q", return only the event times generated so far
    if (pauseData$menuChoice == "q") {
        loc <- Locate(min(i, totalSteps))
        return(BuildResult(loc$r, loc$j))
    }

    # if we get to here with positive plot delay, final plot is already
    # shown, so we can leave with no further plot
    if (plotDelay > 0)  return(BuildResult())

    # otherwise, display the final plot (whether from plotDelay == 0 or
    # plotDelay == -1 w/ user entry 'e')
    PlotFigures(totalSteps, forceDraw = TRUE)
    dev.flush(dev.hold())

    return(BuildResult())
}



################################################################################
# MakePWLIntensity  -  piecewise-linear intensity function, for iNHPP
# -----------------------------------------------------------------------------
# Validates a data.frame defining a piecewise-linear intensity function
# (time in the first column, rate in the second), and returns the cumulative
# intensity function Lambda (measured from the first time) and its exact
# inverse.  On each segment with initial rate a and slope m, Lambda is the
# quadratic L0 + a s + m s^2 / 2 (s the time since the start of the segment),
# which is inverted using s = 2 d / (a + sqrt(a^2 + 2 m d)), with d = y - L0;
# this form is stable when the slope is zero.
#
# @param intensityFcn data.frame; first column strictly increasing times, second
#                     column non-negative rates (at least one positive)
# @param maxPoints    maximum number of rows (points) allowed in intensityFcn
#
# @returns list with the validated times \code{x} and rates \code{y}, vectorized
#     functions \code{Lambda} and \code{LambdaInv}, and \code{total}, the value
#     of Lambda at the last time
#
# @keywords internal
# @noRd
################################################################################
MakePWLIntensity <- function(intensityFcn, maxPoints)
{
    if (!is.data.frame(intensityFcn) || ncol(intensityFcn) != 2)
        stop(paste("'intensityFcn' must be a data.frame of two columns",
                   "(time, rate)"), call. = FALSE)

    x <- intensityFcn[[1]]
    y <- intensityFcn[[2]]
    k <- length(x)

    if (!is.numeric(x) || !is.numeric(y) || anyNA(x) || anyNA(y) ||
        any(!is.finite(x)) || any(!is.finite(y)))
        stop("'intensityFcn' times and rates must be finite numeric values",
             call. = FALSE)
    if (k < 2)
        stop("'intensityFcn' must have at least 2 rows", call. = FALSE)
    if (k > maxPoints)
        stop("'intensityFcn' must have at most ", maxPoints, " rows",
             call. = FALSE)
    if (any(diff(x) <= 0))
        stop("'intensityFcn' times must be strictly increasing", call. = FALSE)
    if (any(y < 0))
        stop("'intensityFcn' rates must be non-negative", call. = FALSE)

    len   <- diff(x)
    slope <- diff(y) / len
    L     <- c(0, cumsum(len * (y[-k] + y[-1]) / 2))  # Lambda at each time
    total <- L[k]
    if (total <= 0)
        stop("'intensityFcn' must have at least one positive rate", call. = FALSE)

    Lambda <- function(t)
    {
        i <- pmin(findInterval(t, x, rightmost.closed = TRUE), k - 1)
        s <- t - x[i]
        return(L[i] + y[i] * s + slope[i] * s^2 / 2)
    }

    LambdaInv <- function(e)
    {
        i <- pmin(findInterval(e, L, rightmost.closed = TRUE), k - 1)
        d <- e - L[i]
        denom <- y[i] + sqrt(pmax(y[i]^2 + 2 * slope[i] * d, 0))
        s <- ifelse(denom == 0, 0, 2 * d / denom)
        return(x[i] + s)
    }

    return(list(x = x, y = y, Lambda = Lambda, LambdaInv = LambdaInv,
                total = total))
}



################################################################################
# PreviousRealizationColors  -  colors of previous realizations, for iNHPP
# -----------------------------------------------------------------------------
# Returns n colors, in order, for the previous realizations in the realization
# plot.  The candidates are from the Okabe-Ito colorblind-friendly palette;
# any candidate that is too close to sampleColor (CIE76 Delta-E < 30, in CIELAB)
# is skipped, so that the earlier realizations are distinguishable from the
# current one.  If skipping leaves fewer than n, the skipped candidates farthest
# from sampleColor are used to fill out the n.
#
# @param sampleColor color of the current realization
# @param n           number of colors to return
# @param candidates  the colors to choose from, in order of preference
#
# @keywords internal
# @noRd
################################################################################
PreviousRealizationColors <- function(sampleColor, n = 4,
                                      candidates = c("#0072B2",   # blue
                                                     "#E69F00",   # orange
                                                     "#009E73",   # bluish green
                                                     "#CC79A7",   # reddish purple
                                                     "#56B4E9",   # sky blue
                                                     "#D55E00"))  # vermillion
{
    toLab <- function(col)
        convertColor(t(col2rgb(col) / 255), from = "sRGB", to = "Lab")

    cand  <- candidates
    dist  <- sqrt(rowSums((toLab(cand) -
                  matrix(toLab(sampleColor[1]), nrow = length(cand),
                         ncol = 3, byrow = TRUE))^2))
    keep  <- which(dist >= 30)
    if (length(keep) < n) {
        # not enough far-enough candidates; add the farthest of those skipped
        skipped <- setdiff(seq_along(cand), keep)
        keep <- c(keep, skipped[order(dist[skipped], decreasing = TRUE)])
    }
    return(cand[keep][seq_len(n)])
}
