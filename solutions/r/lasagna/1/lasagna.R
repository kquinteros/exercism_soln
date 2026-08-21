# TODO: define the 'expected_minutes_in_oven()' function
expected_minutes_in_oven <- function() {
  #return expected oven time
  60
}
# TODO: define the 'remaining_time_in_minutes()' function
remaining_time_in_minutes <- function(time_in_oven) {
  expected_minutes_in_oven() - time_in_oven
}
# TODO: define the 'prep_time_in_minutes()' function
prep_time_in_minutes <- function(number_of_layers) {
  number_of_layers * 2
}
# TODO: define the 'elapsed_time_in_minutes()' function
elapsed_time_in_minutes <- function(number_of_layers,time_in_oven) {
  (number_of_layers * 2) + time_in_oven
}