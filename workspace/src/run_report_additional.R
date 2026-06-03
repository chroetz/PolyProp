source("common_run.R")
source("common_defaults.R")
source("common_paths.R")

default <- getDefaults()

args <- commandArgs(TRUE)
if (length(args) == 0) {
  runMode <- "s"
} else if (length(args)==1) {
  runMode <- args[1]
} else {
  runMode <- args[1]
}

cmds <- paste0(
  "Rscript report_",
  c(
    "bestTable_additional",
    "lyapunovTable_additional",
    NULL
  ),
  ".R"
)

runCmds(cmds, runMode, "report", qos="short", timeInMin=20)

cmds <- NULL
cmds <- c(
  cmds,
  "Rscript report_attractor.R \"systemLabel='ROSS'\" \"warmUpDuration=50\" \"duration=120\" \"swapAxis=FALSE\"",
  "Rscript report_attractor.R \"systemLabel='CHEN'\" \"warmUpDuration=10\" \"duration=12\" \"swapAxis=FALSE\"",
  "Rscript report_attractor.R \"systemLabel='LU'\" \"warmUpDuration=20\" \"duration=25\" \"swapAxis=FALSE\"",
  "Rscript report_attractor.R \"systemLabel='HALV'\" \"warmUpDuration=20\" \"duration=25\" \"swapAxis=FALSE\"",
  "Rscript report_attractor.R \"systemLabel='AIZ'\" \"warmUpDuration=30\" \"duration=70\" \"swapAxis=FALSE\"",
  "Rscript report_attractor.R \"systemLabel='HROSS'\" \"warmUpDuration=50\" \"duration=150\" \"swapAxis=FALSE\"",
  "Rscript report_attractor.R \"systemLabel='HCHEN'\" \"warmUpDuration=10\" \"duration=16\" \"swapAxis=FALSE\""
)

runCmds(cmds, runMode, "report", qos="short", timeInMin=20)
