check_subset_aes <- function(object){
    if (!is.null(object$mapping$subset) && is.data.frame(object$data)){
        keep <- rlang::eval_tidy(object$mapping$subset, data = object$data)
        keep <- !is.na(keep) & as.logical(keep)
        object$data <- object$data[keep, , drop = FALSE]
        object$mapping <- object$mapping[names(object$mapping) != "subset"]
    }
    return(object)
}

defaults <- function (x, y){
    c(x, y[setdiff(names(y), names(x))])
}

.is_temporal_vec <- function(x) {
    inherits(x, c("Date", "POSIXt", "difftime"))
}

#' @importFrom rlang quo_text
compute_aes <- function(object, plot){
    if ("x" %in% names(object$mapping) && is.data.frame(object$data)) {
        x_col <- tryCatch(rlang::as_name(object$mapping$x), error = function(e) NULL)
        if (is.null(x_col) || !x_col %in% colnames(object$data)) {
            reqaes <- extract_requierd_aes(object)
            mappingx <- object$mapping[names(object$mapping) %in% reqaes]
            geom_target <- if (is.function(object$geom_fun)) object$geom_fun else object$geom
            geomobj <- tryCatch(
                suppressWarnings(suppressMessages(do.call(geom_target, list(mapping = mappingx)))),
                error = function(e) NULL
            )
            geomobj <- .unwrap_first_layer(geomobj)
            if (!is.null(geomobj) && is.function(geomobj$compute_aesthetics)) {
                if (utils::packageVersion("ggplot2") > '3.3.3') {
                    if (isTRUE(object$inherit.aes)) {
                        geomobj$computed_mapping <- defaults(geomobj$mapping, plot$mapping)
                        class(geomobj$computed_mapping) <- "uneval"
                    } else {
                        geomobj$computed_mapping <- geomobj$mapping
                    }
                }
                data_after_cal <- suppressWarnings(geomobj$compute_aesthetics(data = object$data, plot = plot))
                object$data[["x"]] <- data_after_cal[["x"]]
            } else {
                object$data[["x"]] <- rlang::eval_tidy(object$mapping$x, data = object$data)
            }
            object$mapping <- modifyList(object$mapping, aes(x = !!sym("x")))
        }
    }
    return(object)
}

extract_requierd_aes <- function(object){
    geom_target <- if (is.function(object$geom_fun)) object$geom_fun else object$geom
    geomobj <- .probe_layer_proto(geom_target, data = object$data, mapping = object$mapping)
    if (is.null(geomobj)) {
        return(names(object$mapping))
    }
    reqaes <- unique(c(geomobj$geom$required_aes, geomobj$stat$required_aes))
    if (length(reqaes) == 0L) {
        return(names(object$mapping))
    }
    if (any(grepl("\\|", reqaes))){
        flagindex <- grepl("\\|", reqaes)
        tmpreqaes <- reqaes[flagindex]
        reqaes <- reqaes[!flagindex]
        tmpreqaes <- unlist(strsplit(tmpreqaes, "\\|"))
        reqaes <- unique(c(reqaes, tmpreqaes))
    }
    return(reqaes)
}

set_mapping <- function(object){
    aux_x_aes <- intersect(c("xmin", "xmax", "xend"), names(object$mapping))
    has_x <- "x" %in% names(object$mapping)
    if (has_x){
        xid <- tryCatch(as_name(object$mapping$x), error = function(e) NULL)
        if (is.null(xid) || (is.data.frame(object$data) && !xid %in% colnames(object$data))) {
            object$data[["xtmp"]] <- rlang::eval_tidy(object$mapping$x, data = object$data)
            xid <- "xtmp"
            object$mapping <- modifyList(object$mapping, aes(x = !!sym(xid)))
        } else if (xid == "x"){
            object$data[["xtmp"]] <- object$data$x
            xid <- "xtmp"
            object$mapping <- modifyList(object$mapping, aes(x = !!sym(xid)))
        }
        object$has_explicit_x <- TRUE
    } else if (length(aux_x_aes) > 0L && is.data.frame(object$data)) {
        ## Interval/segment geoms without explicit `x` (e.g. geom_ribbon, geom_linerange, geom_errorbar)
        first_aux <- rlang::eval_tidy(object$mapping[[aux_x_aes[1L]]], data = object$data)
        object$data[["xtmp"]] <- first_aux
        xid <- "xtmp"
        object$has_explicit_x <- FALSE
    } else {
        object$data$xtmp <- 0
        xid <- "xtmp"
        object$mapping <- modifyList(object$mapping, aes(x = !!sym(xid)))
        object$has_explicit_x <- TRUE
    }
    if (length(aux_x_aes) > 0L && is.data.frame(object$data)) {
        aux_cols <- character(0)
        for (anm in aux_x_aes) {
            col_nm <- paste0(".fruit_orig_", anm)
            object$data[[col_nm]] <- rlang::eval_tidy(object$mapping[[anm]], data = object$data)
            aux_cols[[anm]] <- col_nm
        }
        object$aux_x_cols <- aux_cols
    }
    return (list(object, xid))
}

.set_pwidth2width <- function(x){
    if (x$geomname == 'geom_tile' && !'width' %in% names(x$params)){
        cli::cli_warn(c("The column of {.field x} aesthetic only have one unique value with {.code geom = geom_tile},",
                        "and the {.arg width} of {.fn geom_tile} is not provided, the {.arg pwidth} will be as {.arg width}."))
        x$params$width <- x$pwidth
    }
    return(x)
}
