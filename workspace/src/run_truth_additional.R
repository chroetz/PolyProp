source("common_run.R")
source("common_defaults.R")

default <- getDefaults()

args <- commandArgs(TRUE)
if (length(args) == 0) {
  runMode <- "s"
} else {
  stopifnot(length(args)==1)
  runMode <- args[1]
}


cmdBase <- makeCmd(
  "truth.R",
  c("duration=%.17g",
    "timeStep=%.17g",
    "systemLabel='%s'",
    "solverPrecision='%s'"
  )
)


additionalSystems <- c("ROSS", "CHEN", "LU", "HALV", "AIZ", "HROSS", "HCHEN")
cmds <- NULL
for (sysName in additionalSystems) {
  for (precision in c("s", "d")) {
    cmds <- c(cmds, sprintf(cmdBase, default[[sysName]]$truthDuration, default[[sysName]]$timeStep, sysName, precision))
  }
}


runCmds(cmds, runMode, label="truth", qos="short", timeInMin=30)

