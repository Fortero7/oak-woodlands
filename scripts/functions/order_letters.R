# Put treatment letters in alphabetical order (FMHB becomes BFHM)
order_letters <- function(x) {
  str_split(str_to_upper(str_trim(x)), "") |>
    map_chr(\(letters) paste(sort(letters), collapse = ""))
}