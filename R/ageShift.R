#' @include mortalityTable.ageShift.R
NULL

#' Return the age shift of the age-shifted life table given the birth year
#'
#' @param object The life table object (class inherited from mortalityTable)
#' @param ... Other parameters (currently unused)
#' @param YOB The birth year for which the age shift should be determined.
#'
#' @examples
#' mortalityTables.load("Austria_Annuities")
#' ageShift(AVOe2005R.male.av, YOB=1910)
#' ageShift(AVOe2005R.male.av, YOB=1955)
#' ageShift(AVOe2005R.male.av, YOB=2010)
#' # A table with trend does NOT have any age shift, so NA is returned:
#' ageShift(AVOe2005R.male, YOB=1910)
#'
#' @exportMethod ageShift
setGeneric("ageShift", function(object, YOB=1975, ...) standardGeneric("ageShift"));

#' @describeIn ageShift Age shifts apply only to mortalityTable.ageShift, so
#'             all other tables return NA.
setMethod("ageShift", "mortalityTable", function(object, YOB, ...) {
    NA
})

#' @describeIn ageShift Return the age shift of the age-shifted life table
#'                      given the birth year
setMethod("ageShift",
          "mortalityTable.ageShift",
          function(object, YOB, ...) {
              shifts = ageShiftTable(object@ageShifts)
              if (length(shifts$YOB) == 0) {
                  return(0)
              }
              # Shift of the last given birth year up to YOB; birth years
              # before the first given one use the first shift
              shifts$shifts[pmax(findInterval(YOB, shifts$YOB), 1)]
          })

