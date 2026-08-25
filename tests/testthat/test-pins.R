# T-001 / T-002 — 取得の同一性(SPEC N-03 / G-01)
test_that("T-001 pins.csv の全行について取得物の SHA256 が一致する", {
  pins <- az_read_pins(file.path(proj_root(), "data", "pins.csv"))
  expect_gt(nrow(pins), 0)
  for (i in seq_len(nrow(pins))) {
    p <- raw_path(basename(pins$url[i]))
    expect_true(file.exists(p), info = pins$id[i])
    expect_identical(az_sha256(p), pins$sha256[i], info = pins$id[i])
    expect_identical(file.size(p), as.numeric(pins$bytes[i]), info = pins$id[i])
  }
})

test_that("T-002 pins に無い URL は拒否される(既定は拒否)", {
  pins <- az_read_pins(file.path(proj_root(), "data", "pins.csv"))
  expect_error(az_pin_for(pins, "https://example.com/not-pinned.txt"), "pin")
})
