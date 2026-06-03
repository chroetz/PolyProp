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
  "solverError_evaluate.R",
  c(
    "truthName='%s'",
    "solverPrecision='%s'"
  )
)

additionalSystems <- c("ROSS", "CHEN", "LU", "HALV", "AIZ", "HROSS", "HCHEN")
cmds <- NULL
for (sysName in additionalSystems) {
  cmds <- c(cmds, sprintf(cmdBase, paste0(sysName, "_ds"), "d"))
  cmds <- c(cmds, sprintf(cmdBase, paste0(sysName, "_sd"), "d"))
}


runCmds(cmds, runMode, label="solErrEva", qos="short", timeInMin=20, memInGb=10)

