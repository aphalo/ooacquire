# D7-H-SMA from 2025

D7_cosine.ls <- list(make = "Bentham Instruments",
                     model = "D7-H-SMA",
                     geometry = "cosine",
                     serial.number = "44501/1",
                     area = pi * (10e-3 / 2)^2, # 10 mm diameter disk
                     fibre = NA_character_)

saveRDS(D7_cosine.ls, file = "./data-raw/calibrations-HR600768/d7-h-2025.rds")
