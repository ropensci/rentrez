context("printing summary records")

test_that("A printed json record shows its last field", {
    json <- '{"result": {"uids": ["1"], "1": {"uid": "1", "title": "a", "genus": "b"}}}'
    rec <- parse_esummary(parse_response(json, "json"), "2.0", FALSE)
    expect_output(print(rec), "with 3 items:.*uid.*title.*genus")
})

test_that("A printed version 1.0 record leaves out the xml file", {
    xml <- '<eSummaryResult><DocSum><Id>1</Id><Item Name="Title" Type="String">a</Item></DocSum></eSummaryResult>'
    rec <- parse_esummary(parse_response(xml, "xml"), "1.0", FALSE)
    expect_named(rec, c("Title", "file"))
    expect_output(print(rec), "with 1 items:\n[^\n]*Title *$")
})
