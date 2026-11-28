#' @param maxInSystem
#'    maximum number of customers that the system can hold (server(s) plus queue). 
#'    Infinite by default.  Arrivals rejected because the system is full
#'    still count toward \code{maxArrivals}.
#' @param showProgress
#'    if TRUE, displays a progress bar on screen during no-animation execution
