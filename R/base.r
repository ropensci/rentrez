#What's going on under the hood. As far as possible we are following the best
#practices for API packages suggested by hadly/httr:
#
#  https://cran.r-project.org/web/packages/httr/vignettes/api-packages.html
#
#and also conforming to the NBCI's requirements about rate limiting and 
#adding identifiers to each request:
#
# https://www.ncbi.nlm.nih.gov/books/NBK25497/#chapter2.Usage_Guidelines_and_Requirements
#




#As per NCBI's documentation -- we set tool developer's email and tool name:
entrez_email <- function() 'samuelbharti.io@gmail.com'
entrez_tool <- function() 'rentrez'

#Create a URL for the EUtils API. 
#
# This function is used by all the API-querying functions in rentrez to build
# the appropriate url. Required arguments for each endpoint are handled by
# specific functions. All of these functions can use the id_or_webenv() function
# (below) to ensure that at least on of these arguments are provided and the
# sleep_time() function to set the appropriate time to wait between requests.
#
# if debug_mode is set to TRUE the function returns a list with the URL, the
# arguments and the HTTP method that would have been used (useful for
# debugging and used in the test suite).

make_entrez_query <- function(util, config, interface=".fcgi?", by_id=FALSE, debug_mode=FALSE, ...){
    uri <- paste0("https://eutils.ncbi.nlm.nih.gov/entrez/eutils/", util, interface)
    args <- lapply(list(..., email=entrez_email(), tool=entrez_tool()), plain_number)
    if(!("api_key" %in% names(args))){ #no api key set, try to use the sytem var
        if(is_entrez_key_set()){
            args$api_key <- Sys.getenv('ENTREZ_KEY')
        }
    }
    id_length <- length(args$id)
    #A by_id request has one id field for each id, which is how NCBI is asked
    #to answer each id on its own. By GET those fields are written into the
    #url here, because httr keeps only the first of several query fields with
    #one name. By POST they go in the body with the other fields, so the url
    #stays short however many ids there are.
    id_fields <- NULL
    get_uri <- uri
    if("id" %in% names(args)){
        if(by_id){
            id_fields <- as.list(args$id)
            names(id_fields) <- rep("id", id_length)
            get_uri <- paste0(uri, paste0("id=", args$id, collapse="&"))
            args$id <- NULL
        } else {
            args$id <- paste(args$id, collapse=",")
        }
    }
    method <- request_method(get_uri, args, id_length)
    if(method == "POST"){
        args <- c(args, id_fields)
    } else {
        uri <- get_uri
    }
    if(debug_mode){
        return( list(uri = uri, args=args, method=method ) )
    }
    
    #Seemingly, NCBI moved to https but not https v2.0?
    # (thanks Jeff Hammerbacher for report/solution)
    #
    # if no httr::config was passed we will add one
    if(is.null(config)){
         config = httr::config(http_version = 2)
    # otherwise add https version, checking we aren't overwriting something
    # passed in (seems unlikely, but worth checking?)
    # 
    } else {
        if ("http_version" %in% names(config$options)) {
            warning("Over-writing httr config options for 'http_version', as NCBI servers require v1.1")
        }
        config$options$http_version <- 2        
    }

    if(method == "POST"){
        response <- httr::POST(uri, body=args, config= config)
    } else {
        response <- httr::GET(uri, query=args, config= config)
    }
    entrez_check(response)
    Sys.sleep(sleep_time(args))
    httr::content(response, as="text", encoding="UTF-8")
}


#Write a number in plain digits. R writes a round number from 100000 up in
#scientific notation, and NCBI does not read that as the number (#158). Whole
#numbers, which is what ids, retmax and retstart are, go through sprintf() in
#one call. Any other number is written one value at a time, so one decimal
#does not add a ".0" to the rest. A list is handled item by item.
plain_number <- function(x){
    if(is.list(x)){
        return(lapply(x, plain_number))
    }
    if(!is.numeric(x)){
        return(x)
    }
    if(!is.object(x) && all(is.finite(x)) && all(x == trunc(x))){
        return(sprintf("%.0f", x + 0))
    }
    unname(vapply(x, format, character(1), scientific=FALSE, trim=TRUE, digits=15))
}

#The longest url sent by GET. NCBI answers a longer one with HTTP 414: on
#2026-11-15 a pubmed search with a url of 4098 characters went through and one
#of 4308 characters did not. The cut-off sits about a thousand characters
#under that. A request for 200 numeric ids still fits below it and stays on
#GET.
max_url_length <- function() 3000

#Choose GET or POST for a request. GET is the default, because its url holds
#the whole query and entrez_check() quotes that url in error messages. Two
#kinds of request go by POST, which carries the same fields in the body: one
#with more than 200 ids, and one whose url would be too long (#163).
request_method <- function(uri, args, id_length){
    if(id_length > 200){
        return("POST")
    }
    if(nchar(httr::modify_url(uri, query=args)) > max_url_length()){
        return("POST")
    }
    "GET"
}


#set the sleep time, depending on presence of api_key in the arguments. Used by
# make_entrez_query. These add a little extra time as we still frequently hit
# the rate-limit when using 1/10 and 1/3 as times
sleep_time <- function(argument_list){
    if("api_key" %in% names(argument_list)){
        return(0.13)
    }
    0.35
}
##
# Check for that we have either the ID or the web-history functions are 
# specified for those functions that need one.
##

id_or_webenv <- function(){
    args <- sys.frame(sys.parent())
    msg <- "Must specify either (not both) 'id' or 'web_history' arguments" 
    if(!is.null(args$id)){
        if(!is.null(args$web_history)){
            stop(msg, call.=FALSE)
        }
        if (length(args$id) == 0){
            stop("Vector of IDs to send to NCBI is empty, perhaps entrez_search or entrez_link found no hits?", call.=FALSE)        
        }
        return(list(id=args$id))
    }
    if(is.null(args$web_history)){
        stop(msg, call.=FALSE)
    }
    list(WebEnv=args$web_history$WebEnv, query_key=args$web_history$QueryKey)
}


#Strip the API key out of anything bound for an error message. People paste
#these errors into bug reports, and the key belongs to the reporter's NCBI
#account, so it must not go with them. It arrives two ways: as a query
#parameter in the url, and echoed back by NCBI in the body of a 400 reply.
#A url can carry two spellings at once, so replace every match, not the first.
redact_key <- function(x){
    x <- gsub("(api_key=)[^&]*", "\\1<redacted>", x, ignore.case=TRUE)
    gsub('("api[-_]?key"[[:space:]]*:[[:space:]]*")[^"]*', "\\1<redacted>", x,
         ignore.case=TRUE)
}


entrez_check  <- function(req){
  if (req$status_code < 400) {
      return(invisible())
  }
  if (req$status_code == 414){
      stop("HTTP failure 414, the request is too large. For large requests, try using web history as described in the rentrez tutorial\nQuery: ", redact_key(req$url))
  }
  if (req$status_code == 502){
      stop("HTTP failure: 502, bad gateway. This error code is often returned when trying to download many records in a single request.  Try using web history as described in the rentrez tutorial\nQuery: ", redact_key(req$url))
  }
  #NCBI echoes a rejected key back in the body, so redact that too
  message <- redact_key(httr::content(req, as="text", encoding="UTF-8"))
  if (req$status_code == 429){
     #too many requests. First sleep to prevent us racking up more
     Sys.sleep(0.3)
     stop(paste("HTTP failure: 429, too many requests. Functions that contact the NCBI should not be called in parallel. If you are using a shared IP, consider registerring for an API key as described in the rate-limiting section of rentrez tutorial. NCBI message:\n", message, "\nQuery:", redact_key(req$url)))
  }
  stop("HTTP failure: ", req$status_code, "\n", message, "\nQuery: ", redact_key(req$url), call. = FALSE)
}


#Does  a parsed-xml object contains ERRORs as reported by NCBI
#(i.e. <ERROR> entry's in a valid XML):
check_xml_errors <- function(x){
    errs <- x["//ERROR"]
    if( length(errs) > 0){
        for(e in errs){
            warning(xmlValue(e))
        }
    }
    invisible()
}


parse_response <- function(x, type=NULL){
    res <- switch(type, 
            "json" = fromJSON(x),
            "xml"  = xmlTreeParse(x, useInternalNodes=TRUE),
            "native"  = xmlTreeParse(x, useInternalNodes=TRUE),
            "gbc"  = xmlTreeParse(x, useInternalNodes=TRUE),
            "gpc"  = xmlTreeParse(x, useInternalNodes=TRUE),
            "ipg"  = xmlTreeParse(x, useInternalNodes=TRUE),
            "text" = x, #citmatch uses plain old plain text
             x #fall-through, if in doubt, return un-parsed response
    )
    return(res)
}

#contsructor for web history objects
web_history <- function(WebEnv, QueryKey){
    res <- list(WebEnv=WebEnv, QueryKey=QueryKey)
    class(res) <- list("web_history", "list")
    res
}

#'@export
print.web_history <- function(x, ...){
    cat("Web history object (QueryKey = ", x$QueryKey,
        ", WebEnv = ", substr(x$WebEnv, 1, 12), "...", ")\n",sep="")    
}



add_class <- function(x, new_class){
    class(x) <- c(new_class, class(x))
    x
}

.last <- function(s){
    len <- nchar(s)
    substr(s, len-1, len)
}
