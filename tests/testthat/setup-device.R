# Some of these tests build a drawing, and a few of the things they build it
# with -- ggplot2's text measurement above all -- need an open graphics device.
# Without one R opens `Rplots.pdf` in the working directory, which is how a
# test suite comes to leave a file behind. A null PDF device satisfies them and
# writes nothing.
grDevices::pdf(NULL)
withr::defer(grDevices::dev.off(), teardown_env())
