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
  "forecast.R",
  c(
    "randomSeed=%d",
    "truthName='%s_ds'",
    "testMode='sequential'",
    "testDuration=%d",
    "nObs=%s",
    "nSteps=2^3",
    "nDegs=%s",
    "normalization='full'",
    "methodPrecision='d'"
  )
)




additionalSystems <- c("ROSS", "CHEN", "LU", "HALV", "AIZ", "HROSS", "HCHEN")
cmds <- NULL
for (randomSeed in randomSeeds) {
  for (sysName in additionalSystems) {
    cmds <- c(cmds, sprintf(cmdBase, randomSeed, sysName, default[[sysName]]$testDuration, "2^(15)", "1:8"))
  }
}


runCmds(cmds, runMode, "add_dsd_f_s", qos="short", timeInMin=60)
