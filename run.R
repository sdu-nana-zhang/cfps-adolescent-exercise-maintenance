options(encoding = "UTF-8")
primary <- new.env()
source("R/01_primary.R", local=primary, encoding="UTF-8")
source("R/02_prior_exercise.R", local=primary, encoding="UTF-8")
source("R/03_transitions.R", local=new.env(), encoding="UTF-8")
source("R/04_transition_sensitivity.R", local=new.env(), encoding="UTF-8")
writeLines(capture.output(sessionInfo()), file.path(Sys.getenv("CFPS_OUT_DIR","results"),"sessionInfo.txt"))

