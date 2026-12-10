context("numbers in a request")

# R writes a round number from 100000 up in scientific notation, and NCBI does
# not read that as the number. ESearch rejected 1e+05 as a retmax and as a
# retstart, EFetch went back to the first record for a retstart of 1e+05, and
# the id 3e+07 was taken for the two ids 3 and 7 (#158). debug_mode returns the
# request make_entrez_query() would send. No network needed.
request <- function(...) {
    rentrez:::make_entrez_query(..., config = list(), debug_mode = TRUE)
}

test_that("retmax and retstart go out in plain digits", {
    search <- request("esearch", db = "pubmed", term = "Cancer",
                      retmax = 100000, retstart = 2e6)$args
    expect_equal(search$retmax, "100000")
    expect_equal(search$retstart, "2000000")
    fetch <- request("efetch", db = "nuccore", WebEnv = "MCID_abc", query_key = "1",
                     rettype = "fasta", retstart = 100000, retmax = 500)$args
    expect_equal(fetch$retstart, "100000")
    expect_equal(fetch$retmax, "500")
})

# 15000000 is written 1.5e+07, which NCBI took for the ids 1, 5 and 7.
test_that("round numeric ids go out in plain digits", {
    expect_equal(request("esummary", db = "pubmed", id = c(30000000, 15000000))$args$id,
                 "30000000,15000000")
    by_id <- request("elink", dbfrom = "pubmed", db = "pmc", id = c(30000000, 15000000),
                     by_id = TRUE)
    expect_true(grepl("id=30000000&id=15000000", by_id$uri, fixed = TRUE))
})

# Ids collected in a list are pasted into the request like a vector, so the
# numbers in it need the same treatment and the text in it none.
test_that("numbers in a list of ids go out in plain digits", {
    expect_equal(request("esummary", db = "pubmed", id = list(30000000, 15000000))$args$id,
                 "30000000,15000000")
    expect_equal(rentrez:::plain_number(list(30000000, "NM_001126.4")),
                 list("30000000", "NM_001126.4"))
})

# R already writes an integer in plain digits. It comes out as text all the
# same, like every other number in the request.
test_that("an integer is still sent in plain digits", {
    expect_equal(request("esearch", db = "pubmed", term = "Cancer", retmax = 100000L)$args$retmax,
                 "100000")
})

test_that("whole numbers keep their sign and their size, without names", {
    expect_equal(rentrez:::plain_number(c(a = -100000, b = 1e15, c = 2020360999999)),
                 c("-100000", "1000000000000000", "2020360999999"))
})

# A number that is not whole is written on its own. Written together with the
# others, one decimal would give every value in the vector a decimal place.
test_that("a decimal or a missing value does not change the numbers beside it", {
    expect_equal(rentrez:::plain_number(c(a = -100000, b = 1e15, c = 1e-5, d = NA)),
                 c("-100000", "1000000000000000", "0.00001", "NA"))
    expect_equal(rentrez:::plain_number(c(100000, 0.5)), c("100000", "0.5"))
    expect_equal(rentrez:::plain_number(c(100000, NA)), c("100000", "NA"))
})

# format() keeps seven significant digits unless told otherwise, which would
# turn 1234567.5 into 1234568.
test_that("a number keeps all of its digits", {
    expect_equal(rentrez:::plain_number(1234567.5), "1234567.5")
})

test_that("anything that is not a number is sent as it was given", {
    args <- request("esearch", db = "pubmed", term = "1e+05", id = "NM_001126.4")$args
    expect_equal(args$term, "1e+05")
    expect_equal(args$id, "NM_001126.4")
    expect_null(rentrez:::plain_number(NULL))
    expect_identical(rentrez:::plain_number(TRUE), TRUE)
})
