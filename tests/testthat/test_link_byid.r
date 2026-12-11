context("elink by_id")

# In by_id mode the result should always be a list (one elink per id), even for
# a single id, and the call should not emit a spurious "invalid id" warning.
test_that("by_id=TRUE returns a one-element list with no spurious warning", {
    skip_on_cran()
    #only the call is wrapped. A testthat failure is an error condition too, so
    #an expectation inside this tryCatch would be reported as a skip instead.
    seen <- NULL
    res <- withCallingHandlers(
        tryCatch(entrez_link(db="protein", dbfrom="gene", id="93100", by_id=TRUE),
                 error = function(e){
                     #only the network earns a skip here. A parser throwing is
                     #the bug this file exists to catch.
                     if(!is_network_error(e)) stop(e)
                     skip(paste("NCBI not available:", conditionMessage(e)))
                 }),
        warning = function(w){
            seen <<- c(seen, conditionMessage(w))
            invokeRestart("muffleWarning")
        })
    expect_null(seen)
    expect_s3_class(res, "elink_list")
    expect_equal(length(res), 1)
})

# by_id must not be a way around the guard that reports an NCBI error: a reply
# carrying no LinkSet is a failure whichever mode asked for it. No network.
test_that("by_id=TRUE still reports a reply that carried no LinkSet", {
    err <- XML::xmlTreeParse(
        "<eLinkResult><ERROR>Exception: llinkslib command not supported</ERROR></eLinkResult>",
        useInternalNodes = TRUE)
    for (mode in c(TRUE, FALSE)) {
        msg <- tryCatch(
            suppressWarnings(rentrez:::parse_elink(err, cmd = "neighbor",
                                                   by_id = mode, id = 1)),
            error = conditionMessage)
        expect_true(grepl("no LinkSet", msg, fixed = TRUE), info = paste("by_id =", mode))
        expect_true(grepl("llinkslib command not supported", msg, fixed = TRUE),
                    info = paste("by_id =", mode))
    }
})

# With by_id, NCBI sends one LinkSet per id and each is parsed on its own. Four
# parsers searched the whole reply instead of the LinkSet they were given, so
# every id got the links of all the ids, and neighbor_history failed on a names
# error (#222). The replies below are trimmed from real ones for the PubMed ids
# 19880848 and 22883857. No network needed.
byid_reply <- function(...) {
    XML::xmlTreeParse(paste0("<eLinkResult>", ..., "</eLinkResult>"),
                      useInternalNodes = TRUE)
}
parse_byid <- function(reply, cmd) rentrez:::parse_elink(reply, cmd = cmd, by_id = TRUE)

linkout_set <- function(id, url, provider) paste0(
    "<LinkSet><DbFrom>pubmed</DbFrom><IdUrlList><IdUrlSet><Id>", id, "</Id>",
    "<ObjUrl><Url>", url, "</Url><Category>Full Text Sources</Category>",
    "<Provider><Name>", provider, "</Name></Provider></ObjUrl>",
    "</IdUrlSet></IdUrlList></LinkSet>")

test_that("each id gets its own linkouts", {
    reply <- byid_reply(
        linkout_set("19880848", "https://academic.oup.com/eurheartj/article-lookup/doi/10.1093/eurheartj/ehp477",
                    "Silverchair Information Systems"),
        linkout_set("22883857", "https://doi.org/10.1111/j.1755-0998.2012.03174.x", "Wiley"))
    for (cmd in c("llinks", "llinkslib", "prlinks")) {
        res <- parse_byid(reply, cmd)
        expect_equal(names(res[[1]]$linkouts), "ID_19880848", info = cmd)
        expect_equal(names(res[[2]]$linkouts), "ID_22883857", info = cmd)
        expect_equal(res[[2]]$linkouts[[1]][[1]]$Provider$Name, "Wiley", info = cmd)
        expect_equal(unname(unlist(linkout_urls(res[[2]]))),
                     "https://doi.org/10.1111/j.1755-0998.2012.03174.x", info = cmd)
    }
})

link_info <- function(db, name) paste0(
    "<LinkInfo><DbTo>", db, "</DbTo><LinkName>", name, "</LinkName></LinkInfo>")
acheck_set <- function(id, ...) paste0(
    "<LinkSet><DbFrom>pubmed</DbFrom><IdCheckList><IdLinkSet><Id>", id, "</Id>",
    ..., "</IdLinkSet></IdCheckList></LinkSet>")

test_that("each id gets its own list of linked databases", {
    res <- parse_byid(byid_reply(
        acheck_set("19880848", link_info("medgen", "pubmed_medgen"),
                   link_info("pmc", "pubmed_pmc_refs")),
        acheck_set("22883857", link_info("pmc", "pubmed_pmc_refs"),
                   link_info("pubmed", "pubmed_pubmed"))), "acheck")
    expect_equal(names(res[[1]]$linked_databses), c("pubmed_medgen", "pubmed_pmc_refs"))
    expect_equal(names(res[[2]]$linked_databses), c("pubmed_pmc_refs", "pubmed_pubmed"))
    expect_equal(res[[2]]$linked_databses$pubmed_pubmed$DbTo, "pubmed")
})

# Without by_id, NCBI puts every id in one LinkSet, and the databases of all
# the ids come back in one list, as before.
test_that("acheck without by_id still lists the databases of every id", {
    joint <- byid_reply(
        "<LinkSet><DbFrom>pubmed</DbFrom><IdCheckList>",
        "<IdLinkSet><Id>19880848</Id>", link_info("medgen", "pubmed_medgen"), "</IdLinkSet>",
        "<IdLinkSet><Id>22883857</Id>", link_info("pubmed", "pubmed_pubmed"), "</IdLinkSet>",
        "</IdCheckList></LinkSet>")
    res <- rentrez:::parse_elink(joint, cmd = "acheck", by_id = FALSE)
    expect_equal(names(res$linked_databses), c("pubmed_medgen", "pubmed_pubmed"))
})

history_set <- function(id, names, keys) paste0(
    "<LinkSet><DbFrom>pubmed</DbFrom><IdList><Id>", id, "</Id></IdList>",
    paste0("<LinkSetDbHistory><LinkName>", names, "</LinkName>",
           "<QueryKey>", keys, "</QueryKey></LinkSetDbHistory>", collapse = ""),
    "<WebEnv>MCID_6b1b5b2565a12e644b090e38</WebEnv></LinkSet>")

# Any reply with two LinkSets failed: the names were read from all of them and
# the keys from one. The two ids have different numbers of histories here, so
# a name or a key taken from the wrong LinkSet shows.
test_that("each id gets its own web histories", {
    res <- parse_byid(byid_reply(
        history_set("19880848", c("pubmed_medgen", "pubmed_pmc_refs"), c("17", "37")),
        history_set("22883857", "pubmed_pmc_refs", "92")), "neighbor_history")
    expect_equal(names(res[[1]]$web_histories), c("pubmed_medgen", "pubmed_pmc_refs"))
    expect_equal(names(res[[2]]$web_histories), "pubmed_pmc_refs")
    expect_equal(res[[1]]$web_histories$pubmed_pmc_refs$QueryKey, "37")
    expect_equal(res[[2]]$web_histories$pubmed_pmc_refs$QueryKey, "92")
    expect_s3_class(res[[2]]$web_histories$pubmed_pmc_refs, "web_history")
})

# NCBI used to answer an id it could not find with the id -1, and rentrez
# warns when it sees one. The warning belongs to the LinkSet that holds the
# -1, so one such LinkSet among three gives one warning, not three.
test_that("an id NCBI could not find warns once", {
    neighbor_set <- function(id) paste0(
        "<LinkSet><DbFrom>pubmed</DbFrom><IdList><Id>", id, "</Id></IdList></LinkSet>")
    seen <- character()
    res <- withCallingHandlers(
        parse_byid(byid_reply(neighbor_set("19880848"), neighbor_set("-1"),
                              neighbor_set("22883857")), "neighbor"),
        warning = function(w) {
            seen <<- c(seen, conditionMessage(w))
            invokeRestart("muffleWarning")
        })
    expect_equal(seen, "Some IDs not found")
    expect_equal(length(res), 3)
})
