## Round half away from zero, as ROUND() in Excel, so that calculations rounded
## at each step give the same numbers in R and in a spreadsheet. Base round()
## rounds half to even on the binary value (e.g. round(0.0025, 3) is 0.002).
## A small tolerance absorbs floating point noise just below a half.
.round_xl <- function(x, digits) {
  sign(x) * floor(abs(x) * 10^digits + 0.5 + sqrt(.Machine$double.eps)) / 10^digits
}
