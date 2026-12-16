stop("Don't run unless target spectrometer is connected")

library(photobiology)
library(rOmniDriver)
library(ooacquire)

D7_cosine.ls <-
  readRDS("data-raw/calibrations-HR600768/d7-h-2025.rds")

w <- init_api()
get_api_version(w)
open_all_spectrometers(w)

descriptor <- get_oo_descriptor(w)

descriptor$w <- NA
descriptor$bench.grating <- "H48"
descriptor$bench.filter <- NA_character_
descriptor$bench.slit <- "010"
descriptor$entrance.optics <- D7_cosine.ls

save(descriptor, file = "data-raw/calibrations-HR600768/HR600768.descriptor.Rda")
