#normgroupxy <- function(refda, targetda, group, targetid, orientation, 
#                        na.rm=TRUE, keepzero=FALSE, ratio=0.38){
#    refda1 <- split(refda, refda[[group]])
#    newval <- lapply(refda1, function(dd) orientation *
#                     normxy(refnum=refda$x, targetnum=dd[[targetid]], ratio=ratio))
#    for (i in seq_len(length(newval))){
#        refda1[[i]][[paste0("new_", targetid)]] <- newval[[i]]
#    }
#    refda <- do.call("rbind", refda1)
#    return(refda)
#}

normxy <- function(refnum, targetnum, na.rm=TRUE, 
                   keepzero=FALSE, ratio=0.38){
    target_sign <- sign(targetnum)
    targetnum <- abs(targetnum)
    if (all(refnum <= 0, na.rm = TRUE)){
        refnum <- abs(refnum)
        if (all(target_sign <=0, na.rm = TRUE)){
            orientation <- 1
        }else{
            orientation <- -1
        }
    }else{
        if (all(target_sign <= 0, na.rm = TRUE)){
            orientation <- -1
        }else{
            orientation <- 1
        }
    }
    refnum <- checkref(refnum)
    rmax <- max(refnum, na.rm=na.rm) * ratio
    if (!keepzero){
        rmin <- min(refnum[refnum!=0], na.rm=na.rm)
    }else{
        rmin <- min(refnum, na.rm=na.rm)
    }
    tmax <- max(targetnum, na.rm=na.rm)
    tmin <- min(targetnum, na.rm=na.rm)
    if (!is.finite(tmax) || !is.finite(tmin) || tmax == tmin) {
        newnum <- rep((rmax + rmin) / 2, length(targetnum))
    } else {
        k <- (rmax - rmin)/(tmax - tmin)
        newnum <- k*(targetnum - tmin) + rmin
    }
    newnum[targetnum==0] <- 0
    newnum <- target_sign * newnum
    if (all(target_sign <=0, na.rm = TRUE) && orientation==-1){
        return(newnum)
    }else if(all(target_sign <= 0, na.rm = TRUE) && orientation==1){
        newnum <- -1 * newnum
        return(newnum)
    }else{
        newnum <- orientation * newnum
        return(newnum)
    }
}

checkref <- function(refnum){
    ZAP <- .Machine$double.xmin
    rmin <- min(refnum, na.rm=TRUE)
    rmax <- max(refnum, na.rm=TRUE)
    refnum <- c(rmin, ZAP, rmax)
    return(refnum)
}

#' @importFrom rlang get_expr
reset_params <- function(defaultp, inputp){
    if (is.null(get_expr(inputp))){
        return(NULL)
    }
    inputp <- parse_list_input(input=inputp)
    intdi <- intersect(names(inputp), names(defaultp))
    setd <- setdiff(names(defaultp), names(inputp))
    seti <- setdiff(names(inputp), names(defaultp))
    intdi <- inputp[match(intdi, names(inputp))]
    setd <- defaultp[match(setd, names(defaultp))]
    seti <- inputp[match(seti, names(inputp))]
    newp <- c(intdi, setd, seti)
    return(newp)
}

#' @importFrom rlang get_env
parse_list_input <- function(input){
    expr <- get_expr(input)
    env <- get_env(input)
    inputp <- as.list(expr)
    inputp <- inputp[nchar(names(inputp)) > 0]
    for (i in seq_len(length(inputp))){
        if (is.symbol(inputp[[i]])){
            values <- as.vector(inputp[[i]], mode="character")
            inputp[[i]] <- get(values, envir = env)
        }
    }
    return (inputp)
}

extract_dot_params <- function(defaultp, inputp){
    if (is.null(inputp)){
        return(NULL)
    }
    dotname <- setdiff(names(inputp), names(defaultp))
    dotp <- inputp[match(dotname, names(inputp))]
    return (dotp)
}

confuse_params <- function(inputp){
    if (!is.null(inputp$line.colour)){
        inputp$line.color <- inputp$line.colour
        inputp$line.colour <- NULL    
    }
    if (!is.null(inputp$line.col)){
        inputp$line.color <- inputp$line.col
        inputp$line.col <- NULL
    }
    if (!is.null(inputp$title.colour)){
        inputp$title.color <- inputp$title.colour
        inputp$title.colour <- NULL
    }
    if (!is.null(inputp$title.col)){
        inputp$title.color <- inputp$title.col
        inputp$title.col <- NULL
    }
    return(inputp)
}

.fruit_layer_cache <- new.env(parent = emptyenv())

.unwrap_first_layer <- function(obj) {
    if (inherits(obj, "Layer")) {
        return(obj)
    }
    if (is.list(obj)) {
        for (el in obj) {
            lyr <- .unwrap_first_layer(el)
            if (!is.null(lyr)) return(lyr)
        }
    }
    NULL
}

.resolve_geom_fun <- function(geom, env = parent.frame()) {
    if (is.function(geom)) {
        return(geom)
    }
    if (is.character(geom) && length(geom) == 1L) {
        if (grepl("::", geom, fixed = TRUE)) {
            parts <- strsplit(geom, "::", fixed = TRUE)[[1L]]
            if (length(parts) == 2L && requireNamespace(parts[1L], quietly = TRUE)) {
                return(tryCatch(getExportedValue(parts[1L], parts[2L]), error = function(e) NULL))
            }
        }
        fn <- tryCatch(get(geom, envir = env, mode = "function"), error = function(e) NULL)
        if (is.function(fn)) return(fn)
        fn <- tryCatch(get(geom, envir = asNamespace("ggplot2"), mode = "function"), error = function(e) NULL)
        return(fn)
    }
    NULL
}

.probe_layer_proto <- function(geom, data = NULL, mapping = NULL, env = parent.frame()) {
    cache_key <- if (is.character(geom) && length(geom) == 1L && is.null(data) && is.null(mapping)) geom else NULL
    if (!is.null(cache_key) && exists(cache_key, envir = .fruit_layer_cache, inherits = FALSE)) {
        return(get(cache_key, envir = .fruit_layer_cache, inherits = FALSE))
    }
    fn <- .resolve_geom_fun(geom, env = env)
    if (!is.function(fn)) {
        return(NULL)
    }
    raw_zero <- tryCatch(suppressWarnings(suppressMessages(fn())), error = function(e) NULL)
    lyr <- .unwrap_first_layer(raw_zero)
    if (!is.null(lyr)) {
        if (!is.null(cache_key)) {
            assign(cache_key, lyr, envir = .fruit_layer_cache)
        }
        return(lyr)
    }

    fmls <- names(formals(fn))
    call_args <- list()
    if (!is.null(data) && ("data" %in% fmls || "..." %in% fmls)) {
        call_args$data <- if (is.data.frame(data) && nrow(data) > 0L) data[1L, , drop = FALSE] else data
    }
    if (!is.null(mapping) && ("mapping" %in% fmls || "..." %in% fmls)) {
        call_args$mapping <- mapping
    }
    if (length(call_args) > 0L) {
        raw_arg <- tryCatch(suppressWarnings(suppressMessages(do.call(fn, call_args))), error = function(e) NULL)
        lyr <- .unwrap_first_layer(raw_arg)
        if (!is.null(lyr)) {
            return(lyr)
        }
    }
    NULL
}

.has_layer_signature <- function(fn) {
    if (!is.function(fn)) {
        return(FALSE)
    }
    fmls <- formals(fn)
    if (is.null(fmls)) {
        return(FALSE)
    }
    fml_names <- names(fmls)
    has_std_formals <- any(c("mapping", "data", "stat", "position") %in% fml_names)
    has_required_arg <- any(vapply(fmls, function(arg) is.symbol(arg) && identical(as.character(arg), ""), logical(1)))
    has_std_formals || has_required_arg
}

check_orientation <- function(x, fn = NULL, data = NULL, mapping = NULL){
    lyr <- .probe_layer_proto(if (!is.null(fn)) fn else x, data = data, mapping = mapping)
    if (is.null(lyr)) {
        return(FALSE)
    }
    'orientation' %in% c(lyr$geom$extra_params, lyr$stat$extra_params)
}

#' @importFrom rlang quo_get_expr quo_get_env
.resolve_geom_spec <- function(x) {
    env <- rlang::quo_get_env(x)
    expr <- quo_get_expr(x)
    fn <- NULL
    if (is.function(expr)) {
        fn <- expr
        nm <- "geom_custom"
    } else if (is.character(expr) && length(expr) == 1L) {
        nm <- sub("^.*::", "", expr)
        fn <- .resolve_geom_fun(expr, env = env)
    } else if (is.call(expr) && identical(as.character(expr[[1L]]), "::")) {
        pkg_nm <- as.character(expr[[2L]])
        fun_nm <- as.character(expr[[3L]])
        nm <- fun_nm
        fn <- .resolve_geom_fun(paste0(pkg_nm, "::", fun_nm), env = env)
    } else if (is.call(expr)) {
        call_head <- rlang::as_label(expr[[1L]])
        nm <- sub("^.*::", "", gsub("^\"|\"$", "", call_head))
        fn <- .resolve_geom_fun(call_head, env = env)
    } else if (is.symbol(expr)) {
        nm <- rlang::as_name(expr)
        fn <- tryCatch(rlang::eval_tidy(x), error = function(e) .resolve_geom_fun(nm, env = env))
    } else {
        nm <- gsub("^\"|\"$", "", rlang::as_label(expr))
        nm <- sub("\\(.*\\)$", "", nm)
        fn <- .resolve_geom_fun(nm, env = env)
    }

    if (!(grepl('^geom_', nm) && is.layer(nm, fn = fn))) {
        cli::cli_abort(c("The {.arg geom} argument should be a name of geometric function defined in {.pkg ggplot2}",
                         "or other {.pkg ggplot2-extension}, for example, 
                         {.code geom = geom_col} or {.code geom = geom_tile} etc."
                         ))
    }
    list(name = nm, fun = fn)
}

.convert_to_name <- function(x){
    .resolve_geom_spec(x)$name
}

is.layer <- function(x, fn = NULL){
    target <- if (!is.null(fn)) fn else .resolve_geom_fun(x)
    if (!is.function(target)) {
        return(FALSE)
    }
    lyr <- .probe_layer_proto(target)
    if (!is.null(lyr)) {
        return(TRUE)
    }
    ## Support parameterized extension geoms (with required args such as `data`) without hardcoding names
    .has_layer_signature(target)
}
