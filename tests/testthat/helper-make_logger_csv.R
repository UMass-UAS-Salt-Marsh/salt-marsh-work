make_logger_csv <- function(serial, times, depths, header_serial = serial) {
   path <- file.path(tempdir(), paste0(serial, "_cal.csv"))

   header <- sprintf(
      paste0(
         '"#","Date Time, GMT-04:00",',
         '"Abs Pres, kPa (LGR S/N: %s, SEN S/N: %s, LBL: kPa)",',
         '"Temp, C (LGR S/N: %s)",',
         '"Abs Pres Barom., kPa (LGR S/N: 99999999)",',
         '"Water Level, meters (LGR S/N: %s)"'
      ),
      header_serial, header_serial, header_serial, header_serial
   )

   rows <- sprintf("%d,%s,100,15,100,%s",
                   seq_along(times),
                   format(times, "%m/%d/%y %I:%M:%S %p"),
                   depths)

   writeLines(c(sprintf('"Plot Title: %s"', serial), header, rows), path)
   path
}
