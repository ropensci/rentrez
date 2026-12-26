context("version 2.0 summaries as xml")

test_that("One version 2.0 xml record comes back as a record", {
    docs <- paste0('<DocumentSummary uid="', 1:2, '"><Title>', c("a", "b"), "</Title></DocumentSummary>")
    parse <- function(docs, always_return_list=FALSE){
        xml <- paste0("<eSummaryResult>", paste(docs, collapse=""), "</eSummaryResult>")
        parse_esummary(parse_response(xml, "xml"), "2.0", always_return_list)
    }
    expect_s3_class(parse(docs[1]), "esummary")
    expect_equal(parse(docs[1])$Title, "a")
    expect_named(parse(docs[1], always_return_list=TRUE), "1")
    expect_named(parse(docs), c("1", "2"))
})
