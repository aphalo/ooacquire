library(readr)
library(ooacquire)

# load an instrument descriptor
load(file = "./data-raw/calibrations-HR600768/HR600768.descriptor.Rda")

# we make sure not to depend on Java code
descriptor$w <- NULL

# descriptor[["bench-lens"]] <- "L2-C"
# descriptor[["detector"]] <- "DET2B-200-850"

descriptor[["time"]] <- NA

# create an object with the parameters for Lasse Ylianttila's original method
# for Maya, not vavailable.
HR600768_ylianttila.mthd <- list()

# create an object with the parameters for a method good only for sunlight,
# not vavailable.
HR600768_sun.mthd <- list()

# create an object with the parameters for simple method for Jaz
# suitable for any light source, but not as good for irradiance.
HR600768_simple.mthd <- list(
  name = "HR600768_simple.mthd",
  correction = "simple",
  spectrometer.sn = descriptor$spectrometer.sn,
  stray.light.method = "simple",
  stray.light.wl = c(218.5, 228.5),
  flt.dark.wl = c(204.6, 219.1),
  flt.ref.wl = c(368.3, 388.3),
  flt.Tfr = 1,
  inst.dark.pixs = 2:4,
  tail.coeffs = c(NA_real_, NA_real_),
  worker.fun = NULL,
  trim = 0.05
)

# create an object with the parameters for simple method for Jaz
# suitable for any light source, but not as good for irradiance.
HR600768_none.mthd <- list(
  name = "HR600768_none.mthd",
  correction = "none",
  spectrometer.sn = descriptor$spectrometer.sn,
  stray.light.method = "none",
  stray.light.wl = c(NA_real_, NA_real_),
  flt.dark.wl = c(204.6, 219.1),
  flt.ref.wl = c(NA_real_, NA_real_),
  flt.Tfr = 1,
  inst.dark.pixs = 2:4,
  tail.coeffs = c(NA_real_, NA_real_),
  worker.fun = NULL,
  trim = 0.05
)

# find calibration files
files <- list.files("data-raw/calibrations-HR600768",
                    pattern = "*cal.rda$",
                    full.names = TRUE)

HR600768_calib_dates.df <-
  read_csv("data-raw/calibrations-HR600768/calibration-dates.csv",
           col_types = "ccTTTc",
           skip = 1,
           locale = locale(tz = "UTC"))

# create a new descriptor for each calibration file
descriptors <- list()
for (f in files) {
  print(f)
  date.row <- which(HR600768_calib_dates.df[["coeffs.file"]] == basename(f))
  name.f <- HR600768_calib_dates.df[["name"]][date.row]
  load(f)
  tmp <- cal.spct
#  names(tmp) <- c("w.length", "irrad.mult")
  # replace calibration in a copy of the descriptor
  descriptor.tmp <- descriptor
  descriptor.tmp <-
    set_descriptor_wl(descriptor = descriptor.tmp,
                      wl = tmp[["w.length"]])
  cal.wl.range <-  tmp[["w.length"]][range(which(tmp[["irrad.mult"]] != 0L))]
  cal.wl.range <-  c(ceiling(cal.wl.range[1]), floor(cal.wl.range[2]))
  cal.wl.range[1] <- max(cal.wl.range[1], 230)
  cal.wl.range[2] <- min(cal.wl.range[2], 1050)
  descriptor.tmp <-
    set_descriptor_irrad_mult(descriptor = descriptor.tmp,
                              irrad.mult = tmp[["irrad.mult"]],
                              wl.range = cal.wl.range,
                              start.date = HR600768_calib_dates.df[["start.date"]][date.row],
                              end.date = HR600768_calib_dates.df[["end.date"]][date.row],
                              cal.source = HR600768_calib_dates.df[["name"]][date.row])

  diffuser.filename <- paste("data-raw/calibrations-HR600768/",
                             HR600768_calib_dates.df[["diffuser.file"]][date.row],
                             sep = "")
  descriptor.tmp$entrance.optics <- readRDS(diffuser.filename)

  descriptors[[name.f]] <- descriptor.tmp
}

print(names(descriptors))

rm(tmp, f, name.f)

stopifnot(names(descriptors) == HR600768_calib_dates.df[["name"]])
stopifnot(basename(files) == HR600768_calib_dates.df[["coeffs.file"]])

HR600768_cal.spct <- cal.spct

HR600768_descriptors <- descriptors

save(HR600768_ylianttila.mthd,
     HR600768_sun.mthd,
     HR600768_simple.mthd,
     HR600768_none.mthd,
     HR600768_descriptors,
     HR600768_calib_dates.df,
     HR600768_cal.spct,
     file = "data/calibs-HR600768.rda")

