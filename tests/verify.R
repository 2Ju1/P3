# Current regression suite; previous suite is preserved under reference/.
arg <- grep("^--file=", commandArgs(), value=TRUE)
source(file.path(dirname(normalizePath(sub("^--file=", "", arg[1]))), "verify_storyline.R"), encoding="UTF-8")
