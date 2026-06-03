source("common_run.R")
source("common_defaults.R")
source("common_paths.R")

default <- getDefaults()

args <- commandArgs(TRUE)
if (length(args) == 0) {
  runMode <- "s"
  folders <- NULL
} else if (length(args)==1) {
  runMode <- args[1]
  folders <- NULL
} else {
  runMode <- args[1]
  folders <- args[-1]
}


cmdBase <- makeCmd(
  "evaluate.R",
  c(
    "folder='%s'"
  )
)


additionalSystems <- c("ROSS", "CHEN", "LU", "HALV", "AIZ", "HROSS", "HCHEN")
folders <- c(paste0(additionalSystems, "_dsd_f_s"), paste0(additionalSystems, "_sdd_f_s"))
cmds <- NULL
for (folder in folders) {
  cmds <- c(cmds, sprintf(cmdBase, folder))
}


runCmds(cmds, runMode, "evaluate", qos="short", timeInMin=10)

