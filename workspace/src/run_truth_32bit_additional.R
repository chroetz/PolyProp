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
  "truth_32bit.R",
  "truthName='%s'"
)

additionalSystems <- c("ROSS", "CHEN", "LU", "HALV", "AIZ", "HROSS", "HCHEN")
cmds <- NULL
for (sysName in additionalSystems) {
  cmds <- c(cmds, sprintf(cmdBase, paste0(sysName, "_dd")))
}

runCmds(cmds, runMode, label="truth", qos="short", timeInMin=10)

