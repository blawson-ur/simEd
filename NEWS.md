# simEd (development version)

* Added `oBatch`, which computes a point estimate and an overlapping-batch
  confidence interval for the mean or a quantile of a (possibly autocorrelated)
  output sequence, such as the wait times returned by `ssq` or `msq`, following
  Su, Pasupathy, Yeh, and Glynn (2024).
* Added `iNHPP`, which visualizes the generation of event times from a
  non-homogeneous Poisson process by inversion of the cumulative intensity
  function.  The intensity function is a piecewise-linear `data.frame` of up to
  25 points (the first time sets the left end of the time axis).  The three
  plots show the intensity function, the inversion of unit-rate Poisson process
  event times across the cumulative intensity function, and the stair-step
  realizations against the cumulative intensity function.  Up to five
  realizations can be plotted (the most recent drawn thicker in `sampleColor`
  and the earlier ones each in a different colorblind-friendly color), with the
  usual `plotDelay` interactive, timed, or final-only display.  With
  `plot = FALSE` there is no limit on the number of realizations.
* Renamed the values returned by `ssq`, `msq`, and `ssqvis`:
  `customerArrivals` is now `numArrivals` and `customerDepartures` is now
  `numDepartures`, for consistency with `numRejections`.  User code that uses
  the old names will find `NULL` and should be updated.
* Corrected `msq` for multiple servers: the job that completes service is now
  the one whose completion time is earliest (previously assumed to be the
  longest-resident job), and wait times are computed correctly when arrivals
  are rejected.
* Corrected `msq` time-averaged number in queue and the queue/server skyline
  values, which previously assumed a single server.
* `msq` now returns `numRejections` and, via new parameters
  `saveRejected` and `saveStartTimes`, vectors `rejected` (one entry per
  arrival) and `startTimes` (one entry per completed job).
* `msq` `startTimes`, `waitTimes`, `serviceTimes`, `sojournTimes`, and
  `serviceTimesPerServer`, and the averages `avgWait`, `avgSojourn`, and
  `serverShare`, now include only jobs that completed service by the end of
  the simulation, so these vectors have no `NA` values and all have length
  `numDepartures`.  `interarrivalTimes` and `rejected` remain one entry
  per arrival.  The arrival time of each completed job is
  `startTimes - waitTimes`.  See the new help sections on indexing and on jobs
  not completed.
* `ssq` now returns `numRejections` and, via new parameters
  `saveRejected` and `saveStartTimes`, vectors `rejected` (one entry per
  arrival) and `startTimes` (one entry per completed job).
* `ssq` `startTimes`, `waitTimes`, `serviceTimes`, and `sojournTimes`, and the
  averages `avgWait` and `avgSojourn`, now include only jobs that completed
  service by the end of the simulation, so these vectors have no `NA` values
  and all have length `numDepartures`.  `interarrivalTimes` and `rejected`
  remain one entry per arrival.  Corrected `avgSojourn`, which was wrong
  (equal to the first job's sojourn time) when no jobs had departed by the end
  of the simulation; `avgWait` and `avgSojourn` are now `NaN` in that case.
  See the new help sections on indexing and on jobs not completed.
* `ssq` now accepts `seed = 1`, consistent with `msq`.
* `ssq` and `msq` interarrival and service functions may now have parameters
  named `time`, `numInSystem`, `numInQueue`, and `numRejections` (with several
  aliases, e.g., `t`), which are filled in with the current state of the
  simulation.  This allows, for example, a service rate that changes over time
  or with the length of the queue.  Functions with no parameters work as
  before.  A function with a required parameter that is not one of these names
  now gives an error when `ssq` or `msq` starts; previously its first parameter
  received the number in the system regardless of its name.  See the new help
  section on state-aware functions.
* `msq` and `ssq` job-viewing output (animation) now handles rejected and
  queued jobs, and lists interarrival time before arrival time.
* Clarified in the `ssq` and `msq` documentation that arrivals rejected
  because the system is full still count toward `maxArrivals`.

# simEd 2.0.2
* Corrected Rd \link{} targets having missing package anchors.

# simEd 2.0.1

* Updated author email addresses to current affiliations.
* Removed `show` parameter from `msq` and `ssq` because of inconsistency with
  meaning/values of `show` parameter in other functions.  Ability to select
  components to display is still available through other existing parameters.
* Added `restorePar` parameter to all i* functions to allow the user to request
  that prior par values not be restored on function exit, permitting multiple 
  visualizations per plot (e.g., 3x3) and/or drawing overlays on visualization.

# simEd 2.0.0

* Added `ssqvis` to illustrate and animate the details of an event-driven
  implementation of a single-server queueing system.  Includes depictions
  of the calendar, inversion for variate generation, system clock and
  timeline, the state of the queueing system, skyline functions, and
  time-persistent and based-on-observation statistics.
* Updated `ssq` and `msq` to include animation capability, illustrating
  current state of the system and skyline functions.
* Added `lehmer` to illustrate and animate the details of a multiplicative
  linear congruential random number generator.
* Added `accrej` to illustrate the technique of acceptance rejection for
  variate generation in situations when inversion is not possible (e.g.,
  for the Beta distribution).
* Added `thinning` to illustrate the technique of thinning for generating
  a non-homogeneous Poisson process.
* Updated `v*` functions to allow returning in list form, primarily for
  use in `ssqvis`.
* Updated `i*` functions to improve step-by-step animation, and to plot
  quantiles only in the inversion process when many variates are generated,
  thereby reducing visual noise.

# simEd 1.0.3

* Added Monte Carlo simulation functions `galileo` and `craps` to simulate,
  respectively, Galileo's dice and the game of craps.
* Includes minor updates to all inversion visualization functions (`ibinom`,
  `iexp`, `igeom`, `igamma`, `inorm`, `iunif`, and `iweibull`), allowing for
  display or suppression of plot title, and to respect by default any existing
  device layout but with ability to override via parameter.
* Includes minor corrections and addenda to pdf/pmf equations in help files.

# simEd 1.0.2

* Updated `ssq` and `msq` help to include examples of passing trace data for
  arrival and service processes.

* Fixed a bug in each of the `inorm` and `iunif` functions in which a stray red
  horizontal line at F(x) = 0 was drawn for distributions with an x range
  having minimum less than 0.

# simEd 1.0.1

* Fixed a potential platform-dependent error in `quantileTPS`, which relied on 
  `cumsum` to produce an exact value for its last vector entry when summing.

* Includes minor updates to correct formatting issues in some of the pdf/pmf
  equations in help files for variate generator functions and inversion
  visualization functions.

