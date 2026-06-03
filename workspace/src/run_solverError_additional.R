source("common_run.R")
source("common_defaults.R")

default <- getDefaults()

args <- commandArgs(TRUE)
if (length(args) == 0) {
  runMode <- "s"
  randomSeeds <- 1
} else {
  stopifnot(length(args)==2)
  runMode <- args[1]
  randomSeeds <- eval(parse(text = args[2]))
}


cmdBase <- makeCmd(
  "solverError.R",
  c(
    "randomSeed=%d",
    "truthName='%s'",
    "timeStep=%g",
    "testDuration=%d",
    "solverPrecision='%s'",
    "nReps=100"
  )
)


additionalSystems <- c("ROSS", "CHEN", "LU", "HALV", "AIZ", "HROSS", "HCHEN")
cmds <- NULL
for (randomSeed in randomSeeds) {
  for (sysName in additionalSystems) {
    cmds <- c(cmds, sprintf(cmdBase, randomSeed, paste0(sysName, "_ds"), default[[sysName]]$timeStep, default[[sysName]]$testDuration, "d"))
    cmds <- c(cmds, sprintf(cmdBase, randomSeed, paste0(sysName, "_sd"), default[[sysName]]$timeStep, default[[sysName]]$testDuration, "d"))
  }
}


runCmds(cmds, runMode, label="solverError", qos="short", timeInMin=400)
