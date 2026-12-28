#' @importFrom ggplot2 geom_segment
#' @importFrom stats aggregate
#' @importFrom stats as.formula
build_grid <- function(dat, xid, position, grid.params, grid.dot.params, y.range){
    newxid <- paste0("new_", xid)
    yr <- y.range
    unique_y <- sort(unique(dat$y[!is.na(dat$y)]))
    flagrev <- is.numeric(dat[[xid]]) &&
        any(is.finite(dat[[xid]])) &&
        all(dat[[xid]] <= 0, na.rm = TRUE) &&
        any(dat[[xid]] < 0, na.rm = TRUE)
    if (!is.null(attr(dat, "axis_breaks"))){
        dat <- attr(dat, "axis_breaks")
    }else{
        dat <- dat[, match(c(xid, newxid), colnames(dat)), drop = FALSE]
    }
    daline1 <- create_text_data(data=dat, origin=xid, newxid=newxid, flagrev=flagrev)
    daline1 <- data.frame(x=daline1[[newxid]], xend=daline1[[newxid]])
    xr <- range(daline1$x, na.rm = TRUE)
    daline1$y <- yr[1]/10
    daline1$yend <- yr[2] + 1
    daline2 <- data.frame(y=c(yr[1]/10, yr[2] + 1),
                          yend=c(yr[1]/10, yr[2] + 1),
                          x=xr[1],
                          xend=xr[2])
    if (!isTRUE(grid.params$vline)){
        daline1 <- rbind(daline1, daline2)
    }else{
        y_vals <- unique(c(yr[1]/10, unique_y))
        daline3 <- data.frame(
            x = rep(xr[1], length(y_vals)),
            xend = rep(xr[2], length(y_vals)),
            y = y_vals,
            yend = y_vals
        )
        daline1 <- rbind(daline1[, c("x", "xend", "y", "yend"), drop = FALSE], daline3)
    }
    lw <- grid.params$linewidth %||% grid.params$size %||% 0.2
    obj1 <- list(linewidth=lw,
                 colour=grid.params$color,
                 alpha=grid.params$alpha,
                 lineend=grid.params$lineend,
                 linejoin=grid.params$linejoin,
                 inherit.aes=grid.params$inherit.aes)
    obj1$data <- daline1
    obj1$mapping <- aes(x=!!sym("x"), xend=!!sym("xend"), y=!!sym("y"), yend=!!sym("yend"))
    obj1$position <- position_identityx(hexpand=position$hexpand)
    extra_grid <- grid.dot.params[!names(grid.dot.params) %in% c("size", "linewidth")]
    obj1 <- c(obj1, extra_grid)
    obj1 <- do.call("geom_segment", obj1)
    return (obj1)
}

#' @importFrom ggplot2 geom_text
build_axis <- function(dat, xid, text, position, axis.params, axis.dot.params, y.range){
    newxid <- paste0("new_", xid)
    yr <- y.range
    flagrev <- is.numeric(dat[[xid]]) &&
        any(is.finite(dat[[xid]])) &&
        all(dat[[xid]] <= 0, na.rm = TRUE) &&
        any(dat[[xid]] < 0, na.rm = TRUE)
    if (!is.null(attr(dat, "axis_breaks"))){
        dat <- attr(dat, "axis_breaks")
    }else{
        dat <- dat[, match(c(xid, newxid), colnames(dat)), drop = FALSE]
    }
    dat <- create_text_data(data=dat, origin=xid, newxid=newxid, flagrev=flagrev)
    if (nrow(dat)==1 && !is.null(text)){
        dat[[xid]] <- text
    }
    obj <- list(size=axis.params$text.size, angle=axis.params$text.angle, inherit.aes=axis.params$inherit.aes)
    obj$data <- dat
    obj$mapping <- aes(x=!!sym(newxid), y=0, label=!!sym(xid))
    if (!is.null(axis.params$text.height)){
        obj$mapping <- aes(x=!!sym(newxid), y=yr[2]*(1 + axis.params$text.height), label=!!sym(xid))
    }
    obj$position <- position_identityx(hexpand=position$hexpand)
    obj <- c(obj, axis.dot.params)
    obj <- do.call("geom_text", obj)
    if (!is.null(axis.params$title)){
        yindex <- ifelse(is.null(axis.params$title.height), 0.1, axis.params$title.height)
        titledat <- data.frame(x=mean(dat[[newxid]], na.rm=TRUE), y=yr[2]*(1+yindex), label=axis.params$title)
        titleobj <- list(size=axis.params$title.size, angle=axis.params$title.angle, 
                         color=axis.params$title.color, inherit.aes=axis.params$inherit.aes)
        titleobj$data <- titledat
        titleobj$mapping <- aes(x=!!sym("x"), y=!!sym("y"), label=!!sym("label"))
        titleobj$position <- position_identityx(hexpand=position$hexpand)
        titleobj <- c(titleobj, axis.dot.params[!names(axis.dot.params) %in% c("vjust", "hjust")])
        titleobj <- do.call("geom_text", titleobj)
        obj <- list(obj, titleobj)
    }
    if (nrow(dat)==1){
        dat2 <- data.frame(x=dat[[newxid]]-yr[1]/8, xend=dat[[newxid]]+yr[1]/8)
    }else{
        dat2 <- data.frame(x=min(dat[[newxid]], na.rm = TRUE),
                           xend=max(dat[[newxid]], na.rm = TRUE))
    }
    obj2 <- list(
                linewidth = axis.params$line.size, 
                colour = axis.params$line.color,
                alpha = axis.params$line.alpha,
                inherit.aes = axis.params$inherit.aes
            )
    dat2$y <- yr[1]/10
    dat2$yend <- yr[1]/10
    obj2$mapping <- aes(x=!!sym("x"),xend=!!sym("xend"),y=!!sym("y"), yend=!!sym("yend"))
    obj2$position <- position_identityx(hexpand=position$hexpand)
    if (nrow(dat)==1){
        dat3 <- data.frame(x=c(dat[[newxid]]-yr[1]/8, dat[[newxid]], dat[[newxid]]+yr[1]/8),
                           xend=c(dat[[newxid]]-yr[1]/8, dat[[newxid]], dat[[newxid]] + yr[1]/8))
    }else{
        dat3 <- data.frame(x=dat[[newxid]], xend=dat[[newxid]])
    }   
    dat3$y <- yr[1]/10
    dat3$yend <- yr[1]/25
    if (axis.params$axis=="x"){
        dat3 <- rbind(dat2, dat3)
        obj2$data <- dat3
        obj2 <- do.call("geom_segment", obj2)
        obj <- list(obj2, obj) 
    }else if(axis.params$axis=="y"){
        dat4 <- data.frame(x=0, xend=0, y=yr[1]/10, yend=yr[2]+1)
        obj2$data <- dat4
        obj2 <- do.call("geom_segment", obj2)
        obj <- list(obj2)
    }else if(axis.params$axis=="xy"){
        dat4 <- data.frame(x=0, xend=0, y=yr[1]/10, yend=yr[2]+1)
        dat2 <- rbind(dat2, dat3, dat4)
        obj2$data <- dat2
        obj2 <- do.call("geom_segment", obj2)
        obj <- list(obj2, obj)
    }
    return(obj)
}

get_temporal_norm <- function(refdata, data, orientation, xid, ratio, nbreak = 4, limits = NULL, aux_x_cols = NULL) {
    orig_t <- data[[xid]]
    if (inherits(orig_t, "POSIXlt")) {
        orig_t <- as.POSIXct(orig_t)
    }
    aux_list <- if (length(aux_x_cols) > 0L) lapply(aux_x_cols, function(cn) data[[cn]]) else list()
    all_t <- orig_t
    if (length(aux_list) > 0L) {
        for (av in aux_list) {
            if (.is_temporal_vec(av)) all_t <- c(all_t, if (inherits(av, "POSIXlt")) as.POSIXct(av) else av)
        }
    }
    n_brk <- if (is.null(nbreak) || !is.finite(nbreak)) 4L else as.integer(nbreak)
    t_range_input <- if (!is.null(limits) && length(limits) >= 2L && .is_temporal_vec(limits)) {
        c(all_t, limits)
    } else {
        all_t
    }
    t_breaks <- pretty(t_range_input, n = n_brk)
    num_vals <- as.numeric(orig_t)
    num_breaks <- as.numeric(t_breaks)
    num_aux <- lapply(aux_list, as.numeric)

    ## Shift relative to minimum temporal anchor so [min_t, max_t] spans [rmin, rmax] linearly
    t0 <- min(c(num_breaks, num_vals, unlist(num_aux)), na.rm = TRUE)
    flat_all <- c(num_breaks, num_vals, unlist(num_aux, use.names = FALSE)) - t0
    scaled_all <- orientation * normxy(refnum = refdata, targetnum = flat_all, keepzero = TRUE, ratio = ratio)

    n_b <- length(num_breaks)
    n_row <- length(num_vals)
    data[[paste0("new_", xid)]] <- scaled_all[(n_b + 1L):(n_b + n_row)]
    cursor <- n_b + n_row
    if (length(aux_x_cols) > 0L) {
        for (anm in names(aux_x_cols)) {
            data[[paste0("new_", anm)]] <- scaled_all[(cursor + 1L):(cursor + n_row)]
            cursor <- cursor + n_row
        }
    }

    brk_labels <- format(t_breaks)
    dabreaks <- data.frame(
        v1 = brk_labels,
        v2 = scaled_all[seq_len(n_b)],
        stringsAsFactors = FALSE
    )
    colnames(dabreaks) <- c(xid, paste0("new_", xid))

    if (!is.null(limits)) {
        num_lim <- as.numeric(limits)
        keep_idx <- extract_interval(num_breaks, num_lim)
        if (any(keep_idx)) {
            dabreaks <- dabreaks[keep_idx, , drop = FALSE]
        }
    }
    attr(data, "axis_breaks") <- dabreaks
    newxexpand <- max(abs(scaled_all), na.rm = TRUE)
    list(data, newxexpand)
}

#' @importFrom stats aggregate
#' @importFrom stats as.formula
get_continuous_norm <- function(refdata, data, orientation, xid, position, geomname, ratio, nbreak, limits = NULL, aux_x_cols = NULL){
    aux_list <- if (length(aux_x_cols) > 0L) lapply(aux_x_cols, function(cn) as.numeric(data[[cn]])) else list()
    combined_x <- c(data[[xid]], unlist(aux_list, use.names = FALSE))
    if (inherits(position, "PositionStackx") || geomname %in% stackpos){
        if (inherits(position, "PositionStackx")){
            valid <- !is.na(data[[xid]]) & !is.na(data[["y"]])
            summed_vals <- if (any(valid)) {
                as.numeric(rowsum(data[[xid]][valid], group = data[["y"]][valid], reorder = FALSE))
            } else {
                0
            }
        }else{
            summed_vals <- combined_x
        }
        if (!any(summed_vals == 0, na.rm = TRUE)){
            dabreaks <- pretty(c(0, summed_vals), n=nbreak)
        }else{
            dabreaks <- pretty(summed_vals, n=nbreak)
        }
    }else{
        dabreaks <- pretty(combined_x, n=nbreak)
    }
    n_b <- length(dabreaks)
    n_row <- nrow(data)
    flat_targets <- c(dabreaks, data[[xid]], unlist(aux_list, use.names = FALSE))
    keep_zero <- length(aux_list) > 0L && any(flat_targets == 0, na.rm = TRUE)
    tmpdanorm <- orientation * normxy(refnum=refdata, targetnum=flat_targets, keepzero=keep_zero, ratio=ratio)
    data[[paste0("new_",xid)]] <- tmpdanorm[(n_b + 1L):(n_b + n_row)]
    cursor <- n_b + n_row
    if (length(aux_x_cols) > 0L) {
        for (anm in names(aux_x_cols)) {
            data[[paste0("new_", anm)]] <- tmpdanorm[(cursor + 1L):(cursor + n_row)]
            cursor <- cursor + n_row
        }
    }
    dabreaks <- data.frame(v1=dabreaks, v2=tmpdanorm[seq_len(n_b)])
    colnames(dabreaks) <- c(xid, paste0("new_",xid))
    if (is.null(limits)){
        limits <- max(combined_x, na.rm = TRUE)
    }
    index.keep <- extract_interval(dabreaks[[xid]], limits)
    dabreaks <- dabreaks[index.keep,,drop=FALSE]
    attr(data, "axis_breaks") <- dabreaks
    newxexpand <- max(abs(tmpdanorm), na.rm=TRUE)
    return(list(data, newxexpand))
}

#' @importFrom rlang quo_text 
extract_interval <- function(x, limits){
    num_lim <- if (is.numeric(limits) || .is_temporal_vec(limits)) {
        as.numeric(limits)
    } else {
        gsub("c\\(", "", gsub(")", "", quo_text(limits))) %>%
            strsplit(split = ",") %>%
            unlist() %>%
            as.numeric()
    }
    num_lim <- num_lim[is.finite(num_lim)]
    if (length(num_lim) == 0L) {
        return(rep(TRUE, length(x)))
    }
    if (length(num_lim) > 1L){
        return((x >= min(num_lim, na.rm = TRUE)) & (x <= max(num_lim, na.rm = TRUE)))
    }else{
        return(x <= max(num_lim, na.rm = TRUE))
    }
}
