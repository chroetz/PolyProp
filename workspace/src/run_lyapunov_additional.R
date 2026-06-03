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
  "lyapunov.R",
  c(
    "truthName='%s_dd'",
    "timeStep=%.17g",
    "steps=1e5",
    "perturbationScale=1e-8",
    "nReps=1e5"
  )
)

additionalSystems <- c("ROSS", "CHEN", "LU", "HALV", "AIZ", "HROSS", "HCHEN")
cmds <- NULL
for (sysName in additionalSystems) {
  cmds <- c(cmds, sprintf(cmdBase, sysName, default[[sysName]]$timeStep))
}

runCmds(cmds, runMode, label="lyapunov", qos="short", timeInMin=300)

