getIntegrateSystem <- function(systemLabel, solverPrecision) {

  unknownSolverErrorMessage <- paste0(
    "Unknown solverPrecision ", solverPrecision, ". Use s (single, 32bit), d (double, 64bit) or m (multi, 512bit).")

  if (stringr::str_detect(systemLabel, "^L96(D(\\d+))?$")) {

    switch(
      solverPrecision,
      s = {Rcpp::sourceCpp("integrate_L96_32bit.cpp");return(integrate_L96_32bit)},
      d = {Rcpp::sourceCpp("integrate_L96_64bit.cpp");return(integrate_L96_64bit)},
      m = stop("For L96, only solverPrecision = 'd' and 's' are implemented."),
      stop(unknownSolverErrorMessage)
    )

  } else {

    switch(
      systemLabel,
      L63 = switch(
        solverPrecision,
        s = {Rcpp::sourceCpp("integrate_L63_32bit.cpp");return(integrate_L63_32bit)},
        d = {Rcpp::sourceCpp("integrate_L63_64bit.cpp");return(integrate_L63_64bit)},
        m = {
          source("common_mplapack.R")
          Rcpp::sourceCpp("integrate_L63_512bit.cpp")
          return(integrate_L63_512bit)
        },
        y = {
          source("common_mplapack.R")
          Rcpp::sourceCpp("integrate_L63_y_512bit.cpp")
          return(integrate_L63_y_512bit)
        },
        stop(unknownSolverErrorMessage)
      ),
      TCSA = switch(
        solverPrecision,
        s = {Rcpp::sourceCpp("integrate_TCSA_32bit.cpp");return(integrate_TCSA_32bit)},
        d = {Rcpp::sourceCpp("integrate_TCSA_64bit.cpp");return(integrate_TCSA_64bit)},
        m = {
          source("common_mplapack.R")
          Rcpp::sourceCpp("integrate_TCSA_512bit.cpp")
          return(integrate_TCSA_512bit)
        },
        stop(unknownSolverErrorMessage)
      ),
      ROSS = switch(
        solverPrecision,
        s = {Rcpp::sourceCpp("integrate_ROSS_32bit.cpp");return(integrate_ROSS_32bit)},
        d = {Rcpp::sourceCpp("integrate_ROSS_64bit.cpp");return(integrate_ROSS_64bit)},
        m = stop("For ROSS, only solverPrecision = 'd' and 's' are implemented."),
        stop(unknownSolverErrorMessage)
      ),
      CHEN = switch(
        solverPrecision,
        s = {Rcpp::sourceCpp("integrate_CHEN_32bit.cpp");return(integrate_CHEN_32bit)},
        d = {Rcpp::sourceCpp("integrate_CHEN_64bit.cpp");return(integrate_CHEN_64bit)},
        m = stop("For CHEN, only solverPrecision = 'd' and 's' are implemented."),
        stop(unknownSolverErrorMessage)
      ),
      LU = switch(
        solverPrecision,
        s = {Rcpp::sourceCpp("integrate_LU_32bit.cpp");return(integrate_LU_32bit)},
        d = {Rcpp::sourceCpp("integrate_LU_64bit.cpp");return(integrate_LU_64bit)},
        m = stop("For LU, only solverPrecision = 'd' and 's' are implemented."),
        stop(unknownSolverErrorMessage)
      ),
      HALV = switch(
        solverPrecision,
        s = {Rcpp::sourceCpp("integrate_HALV_32bit.cpp");return(integrate_HALV_32bit)},
        d = {Rcpp::sourceCpp("integrate_HALV_64bit.cpp");return(integrate_HALV_64bit)},
        m = stop("For HALV, only solverPrecision = 'd' and 's' are implemented."),
        stop(unknownSolverErrorMessage)
      ),
      AIZ = switch(
        solverPrecision,
        s = {Rcpp::sourceCpp("integrate_AIZ_32bit.cpp");return(integrate_AIZ_32bit)},
        d = {Rcpp::sourceCpp("integrate_AIZ_64bit.cpp");return(integrate_AIZ_64bit)},
        m = stop("For AIZ, only solverPrecision = 'd' and 's' are implemented."),
        stop(unknownSolverErrorMessage)
      ),
      HROSS = switch(
        solverPrecision,
        s = {Rcpp::sourceCpp("integrate_HROSS_32bit.cpp");return(integrate_HROSS_32bit)},
        d = {Rcpp::sourceCpp("integrate_HROSS_64bit.cpp");return(integrate_HROSS_64bit)},
        m = stop("For HROSS, only solverPrecision = 'd' and 's' are implemented."),
        stop(unknownSolverErrorMessage)
      ),
      HCHEN = switch(
        solverPrecision,
        s = {Rcpp::sourceCpp("integrate_HCHEN_32bit.cpp");return(integrate_HCHEN_32bit)},
        d = {Rcpp::sourceCpp("integrate_HCHEN_64bit.cpp");return(integrate_HCHEN_64bit)},
        m = stop("For HCHEN, only solverPrecision = 'd' and 's' are implemented."),
        stop(unknownSolverErrorMessage)
      ),
      stop(
        "Unknown systemLabel ", systemLabel,
        ". Use L63 (Lorenz 63), TCSA (Thomas' Cyclically Symmetric Attractor), L96 (Lorenz 96), ",
        "ROSS (Roessler), CHEN (Chen), LU (Lue), HALV (Halvorsen), AIZ (Aizawa), ",
        "HROSS (hyperchaotic Roessler, 4D) or HCHEN (hyperchaotic Chen, 4D).")
    )
  }
}
