
today_pin <- substr(paste(paste(unlist(strsplit(as.character(Sys.Date()),split = "-")), collapse = ""),"0000",sep=""), 3, 12)
tomorrow_pin <- substr(paste(paste(unlist(strsplit(as.character(Sys.Date()+1),split = "-")), collapse = ""),"0000",sep=""), 3, 12)

context("pin_century")

test_that(desc="century",{
  expect_equal(pin_century(pin = today_pin), expected = 20)
  expect_equal(pin_century(pin = tomorrow_pin), expected = 19)
  expect_is(pin_century(pin = today_pin), "numeric")
})


test_that(desc="plus sign pins: century from the year the person turns 100",{
  today <- as.Date("2026-06-01")
  pins <- c("260901+1234", "260101+1234", "250901+1234", "270101+1234", "001218+0000")
  expect_equal(pin_century_plus(pins, today = today), c(19, 19, 19, 18, 19))
})

test_that(desc="plus sign pin of someone turning 100 later this year",{
  skip_if(format(Sys.Date(), "%m%d") == "1231")
  yy <- format(Sys.Date(), "%y")
  body <- paste0(yy, "1231", "123")
  ctrl <- luhn_algo(body, c(2, 1, 2, 1, 2, 1, 2, 1, 2))
  expected <- paste0(as.numeric(format(Sys.Date(), "%Y")) - 100, "1231123", ctrl)
  expect_equal(as.character(as.pin(paste0(yy, "1231+123", ctrl))), expected)
})
