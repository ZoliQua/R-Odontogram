# Generates `inst/extdata/nhanes-perio-synthetic.xpt`.
#
# SYNTHETIC. Not NHANES data and not derived from any NHANES release. The
# values are invented; only the VARIABLE NAMING follows the CDC codebooks, so
# that `read_nhanes()` has something to parse that is shaped like the real
# thing. Three participants, two teeth, the documented site letters, and one
# of each awkward case: a pocket depth of 0 that the payload schema forbids,
# the 99 sentinel for a site that could not be assessed, and a site where the
# file's own LA disagrees with PC - CJ the way the codebook's distal entries
# suggest it might.
#
# Regenerate with: Rscript data-raw/nhanes-synthetic.R
frame <- data.frame(
  SEQN     = c(10001, 10002, 10003),
  # Tooth 03 = FDI 16. Mesio-facial, mid-facial, disto-facial.
  OHX03PCS = c(6, 3, 0),
  OHX03LAS = c(9, 3, 0),
  OHX03CJS = c(-3, 0, 0),
  OHX03PCM = c(4, 2, 2),
  OHX03LAM = c(2, 2, 2),
  OHX03CJM = c(2, 0, 0),
  OHX03PCD = c(5, 99, 3),
  # Participant 1's distal site carries LA = CJ - PC, the reversed
  # subtraction the codebook states for distal sites. PC - CJ would give 2;
  # the file says -2. The reader must reproduce the file, not the formula.
  OHX03LAD = c(-2, 99, 3),
  OHX03CJD = c(3, 99, 0),
  # Tooth 30 = FDI 46. Mesio-lingual and mid-lingual.
  OHX30PCA = c(7, 4, 2),
  OHX30LAA = c(10, 4, 2),
  OHX30CJA = c(-3, 0, 0),
  OHX30PCL = c(3, 3, 2),
  OHX30LAL = c(3, 3, 2),
  OHX30CJL = c(0, 0, 0),
  OHDPDSTS = c(1, 1, 2),
  OHDEXSTS = c(1, 1, 1)
)
stopifnot(all(nchar(names(frame)) <= 8L))
# Version 5, which is what NHANES distributes and what `foreign::read.xport()`
# reads. haven's default of version 8 is unreadable by foreign.
haven::write_xpt(frame, "inst/extdata/nhanes-perio-synthetic.xpt",
                 version = 5, name = "OHXPER")
cat("wrote", nrow(frame), "rows,", ncol(frame), "columns\n")
