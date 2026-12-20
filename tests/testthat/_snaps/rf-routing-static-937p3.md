# scanner: positive control classifies routed, annotated and unrouted calls

    Code
      print(got[, c("line", "status", "rf", "label")], row.names = FALSE)
    Output
       line   status                         rf label
          2   routed hd_rf_for_basis(rf, "LTR")  <NA>
          4   routed                        rf2  <NA>
          5 unrouted                         rf   TOM
          6 unrouted                         rf  <NA>

# scanner: an rf variable assigned in a DIFFERENT function is not routed

    Code
      print(.rf_scan_text(src)[, c("line", "status", "rf")], row.names = FALSE)
    Output
       line   status  rf
          2 unrouted rf2

