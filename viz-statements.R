################################################################################
## Statement classes
## Summary method and draw a tree

setClass(
    Class = "statement_object",
    slots = c(
        output = "list"
    )
)

## Looks up premises based on class name
get_premises <- function(clname) {
    def <- getClass(clname)
    s <- slotNames(def)
    m <- grepl("^premise", s)
    if(!any(m)) {
        return(list(NULL))
    }
    else {
        premises <- lapply(s[m], function(nm) def@slots[[nm]])
        names(premises) <- unlist(premises)
        lapply(premises, get_premises)
    }
}

## Organize premises into a hierarchically organized list
statements <- function(x) {
    if(isS4(x))
        cl <- class(x)
    else if(is.character(x))
        cl <- x
    else
        stop("cannot handle object")
    pr <- get_premises(cl)
    output <- list(pr)
    names(output) <- cl
    new("statement_object", output = output)
}

## Print tree structure of premise statements
setMethod(
    "show",
    "statement_object",
    function(object) {
        tree <- data.tree::as.Node(object@output)
        print(tree)
        invisible(tree)
    }
)

## Plot tree structure of premise statements
setMethod(
    "plot",
    "statement_object",
    function(x, y, ...) {
        tree <- data.tree::as.Node(x@output)
        plot(tree, ...)
    }
)

