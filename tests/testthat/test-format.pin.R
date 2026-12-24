context("format.pin")

x <- structure(c("191212121212", "201212121212", "191212121212", "201212121212", 
            "199106252523", "189611070798", "190011121298", "200809050523", 
            "189101252598", "201401232323"), class = c("AsIs", "pin", "character"))

suppressMessages({
  
  x <- as.pin(fake_pins$pin)
  test_that("format.pin works", {
    expect_is(format(x), "character")
    expect_equal(format_pin(x[1], "%N"), "1212")
    expect_equal(format_pin(x[1], "%P"), "(19) 12-12-12 - 1212")
    expect_equal(format_pin(x[1], "%Y-%m-%d-%N"), "1912-12-12-1212")
  })
  
})
test_that("format_pin keeps coordination numbers, NA and unparsed input", {
  co <- suppressMessages(as.pin(c("196408233234", "196408833223")))
  expect_equal(format_pin(co), c("196408233234", "196408833223"))
  expect_equal(format_pin(co, "%y%m%d-%N"), c("640823-3234", "640883-3223"))
  expect_equal(format_pin(co[2], "%P"), "(19) 64-08-83 - 3223")
  expect_equal(format_pin(as.pin(c("196408233234", NA))), c("196408233234", NA))
  expect_equal(format_pin(c("640823-3234", "19640823-3234")),
               c("196408233234", "196408233234"))
})
