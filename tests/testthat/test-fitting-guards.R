test_that("findGSE_sp handles vector myyfit at itr > 1 and vector xtmp filtering", {
  histo_path <- system.file("extdata", "example.histo", package = "findGSEP")
  skip_if_not(nzchar(histo_path), "Bundled example.histo not found")

  outdir <- tempfile("findgsep_sp_")
  dir.create(outdir, recursive = TRUE)
  on.exit(unlink(outdir, recursive = TRUE), add = TRUE)

  res <- suppressMessages(
    findGSE_sp(
      histo = histo_path,
      sizek = 21,
      outdir = outdir,
      exp_hom = 1600,
      ploidy_ind = 1
    )
  )

  expect_type(res, "list")
  expect_length(res, 5)
  expect_true(all(vapply(res, is.numeric, logical(1))))
  expect_true(all(is.finite(unlist(res))))
  expect_true(file.exists(file.path(
    outdir,
    "v1.94.est.example.histo.genome.size.estimated.k21to21.fitted_hetfit_count.txt"
  )))
})

test_that("findGSE_raw handles vector myyfit at itr > 1 and vector xtmp filtering", {
  histo_path <- system.file("extdata", "example.histo", package = "findGSEP")
  skip_if_not(nzchar(histo_path), "Bundled example.histo not found")

  outdir <- tempfile("findgsep_raw_")
  workdir <- tempfile("findgsep_wd_")
  dir.create(workdir, recursive = TRUE)
  old_wd <- getwd()
  setwd(workdir)
  on.exit({
    setwd(old_wd)
    unlink(outdir, recursive = TRUE)
    unlink(workdir, recursive = TRUE)
  }, add = TRUE)

  expect_no_error(
    suppressMessages(
      findGSE_raw(
        histo = histo_path,
        sizek = 21,
        outdir = outdir,
        exp_hom = 1600
      )
    )
  )

  expect_true(file.exists(file.path(
    outdir,
    "v1.95.est.example.histo.genome.size.estimated.k21to21.fitted.txt"
  )))
})
