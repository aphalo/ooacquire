# read calibration
library(ggspectra)
library(photobiology)
library(ooacquire)

load("data-raw/calibrations-HR600768/HR600768.descriptor.Rda")

read_oo_caldata("./data-raw/calibrations-HR600768/HR600768_cus_20250507.IRRADCAL",
                descriptor = descriptor,
                verbose = TRUE) |>
  oo_calib2irrad_mult(diff.type = "D7-H-SMA") -> cal.spct

class_spct(cal.spct)
names(cal.spct)
cat(comment(cal.spct))
getWhenMeasured(cal.spct)
getWhatMeasured(cal.spct)

# autoplot(cal.spct,
#      annotations = c("+", "boundaries", "title:what:when"))
#
# autoplot(cal.spct,
#      annotations = c("+", "boundaries", "title:what:when"),
#      range = c(NA, NA), norm = 520)

save(cal.spct, file = "./data-raw/calibrations-HR600768/HR600768_2025-05-07_cal.rda")
