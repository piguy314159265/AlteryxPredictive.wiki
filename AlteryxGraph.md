Here are a few functions that can reduce the amount of code required to create plots in out predictive tools. Sticking to convention, `AlteryxGraph2` will call `AlteryxGraph` under the hood when called inside a macro.


```r
#' Get list of arguments to pass to whrParams
#' 
#' @param config list containing plot related configuration elements
#' @param plotPrefix prefix to use for plot, defaults to NULL
getWHRParams = function(config, plotPrefix = NULL){
  makeName <- function(x){
    if (is.null(plotPrefix)) x else paste0(plotPrefix, ".", x)
  }
  whrParams <- c(
    'inches', 'w', 'h', 'cm', 'cm.w', 'cm.h', 'tree.graph.resolution'
  )
  # TODO: ERROR CHECKING
  # Ensure that config contains all required elements
  list(
    whr  = setNames(config[makeName(whrParams)], whrParams)
    pointsize = config[makeName('pointsize')]
  )
}

#' Plot output of an R expression
#' 
#' @param expr code generating a plot
#' @param config list containing plot configuration
#' @param plotPrefix prefix to use for the plot
AlteryxGraph2 <- function(expr, config = NULL, plotPrefix = NULL){
  print_ = function(expr){
    if (inherits(expr, 'ggplot')){
      print(expr)
    } else{
      expr
    }
  }
  if (inAlteryx()){
    whrParams <- getWHRParams(config, plotPrefix)
    whr <- do.call(graphWHR, whrParams$whr)
    AlteryxRDataX::AlteryxGraph(nOutput, width = whr[1], 
      height = whr[2], res = whr[3], pointsize = whrParams$pointsize
    )
    print_(expr)
    invisible(dev.off())
  } else {
    print_(expr)
  }
}
```

