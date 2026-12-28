##' @method ggplot_add fruit_plot
##' @importFrom utils modifyList
##' @importFrom ggplot2 aes scale_color_manual
##' @importFrom rlang as_name quo_name
##' @importFrom ggnewscale new_scale_color
##' @author Shuangbin Xu
##' @export
ggplot_add.fruit_plot <- function(object, plot, object_name, ...){
    object <- check_plotdata(object=object, plot=plot)
    object <- check_subset_aes(object=object)
    object <- build_new_data(object=object, plot=plot)
    if (is.data.frame(object$data) && nrow(object$data) == 0L) {
        cli::cli_warn("No rows in {.fn geom_fruit} matched tip labels in the tree; skipping empty layer.")
        return(plot)
    }
    object <- compute_aes(object=object, plot=plot)
    res <- set_mapping(object=object)
    object <- res[[1]]
    xid <- res[[2]]
    layout <- get_layout(plot)
    flagreverse <- check_reverse(plot=plot)
    if (layout %in% c("inward_circular", "dendrogram") || flagreverse){
        orientation <- -1
    }else{
        orientation <- 1
    }
    offset <- get_offset(plot$data, object$offset)
    if ("xmaxtmp" %in% colnames(plot$data)){
        hexpand2 <- max(abs(plot$data$xmaxtmp), na.rm=TRUE) + offset
    }else{
        hexpand2 <- max(abs(plot$data$x), na.rm=TRUE) + offset
    }
    dat <- object$data
    x_vec <- dat[[xid]]
    aux_x_cols <- object$aux_x_cols
    all_x_vals <- if (length(aux_x_cols) > 0L) {
        c(as.numeric(x_vec), unlist(lapply(aux_x_cols, function(cn) as.numeric(dat[[cn]])), use.names = FALSE))
    } else {
        x_vec
    }
    if (.is_temporal_vec(x_vec)) {
        normres <- get_temporal_norm(
            refdata = plot$data$x,
            data = dat,
            orientation = orientation,
            xid = xid,
            ratio = object$pwidth,
            nbreak = object$axis.params$nbreak,
            limits = object$axis.params$limits,
            aux_x_cols = aux_x_cols
        )
        dat <- normres[[1]]
        newxexpand <- normres[[2]]
    } else if (is.numeric(x_vec) && any(is.finite(all_x_vals)) && !all(all_x_vals == 0, na.rm = TRUE)){
        normres <- get_continuous_norm(refdata=plot$data$x, 
                                       data=dat, 
                                       orientation=orientation,
                                       xid=xid, 
                                       position=object$params$position, 
                                       geomname=object$geomname,
                                       ratio=object$pwidth,
                                       nbreak=object$axis.params$nbreak, 
                                       limits = object$axis.params$limits,
                                       aux_x_cols = aux_x_cols
                                      )
        dat <- normres[[1]]
        newxexpand <- normres[[2]]
    }else{
        if (!is.numeric(x_vec)){
            if (!is.factor(dat[[xid]])){
                dat[[xid]] <- factor(dat[[xid]], levels=sort(unique(as.vector(dat[[xid]]))))
            }
            bp_col <- paste0(xid, "_bp")
            dat[[bp_col]] <- as.numeric(dat[[xid]])
            n_distinct_bp <- length(unique(dat[[bp_col]][!is.na(dat[[bp_col]])]))
            if (n_distinct_bp > 1L){
                dat[[paste0("new_", xid)]] <- orientation * 
                                              normxy(refnum=plot$data$x, targetnum=dat[[bp_col]],
                                                     keepzero=TRUE, ratio=object$pwidth)
            }else{
                dat[[paste0('new_', xid)]] <- 0
                object <- .set_pwidth2width(object)
            }
            if (orientation > 0){
                dat[[paste0("new_", xid)]] <- dat[[paste0("new_", xid)]] + offset
            }
            dat <- dat[order(-dat$y, dat[[paste0("new_", xid)]]),,drop=FALSE]
            newxexpand <- max(abs(dat[[paste0("new_", xid)]]), na.rm=TRUE)
        }else{
            if (!"hexpand" %in% names(object$params$position)){
                dat[[paste0("new_", xid)]] <- data.frame(plot$data, check.names=FALSE)[match(dat$y,plot$data$y),"x"]
            }else{
                dat[[paste0("new_", xid)]] <- 0
            }
            if (length(aux_x_cols) > 0L) {
                for (anm in names(aux_x_cols)) {
                    dat[[paste0("new_", anm)]] <- 0
                }
            }
            newxexpand <- 0
            object <- .set_pwidth2width(object)
        }
    }
    if (layout == 'dendrogram'){
        offset <- abs(offset)
    }
    if ("xmaxtmp" %in% colnames(plot$data)){
        plot$data$xmaxtmp <- plot$data$xmaxtmp + newxexpand + offset
    }else{
        plot$data$xmaxtmp <- plot$data$x + newxexpand + offset
    }
    if ("hexpand" %in% names(object$params$position)){
        if (is.na(object$params$position$hexpand)){
            if (orientation < 0 && layout!='dendrogram'){
                hexpand2 <- abs(hexpand2)
            }
            object$params$position <- .with_hexpand(object$params$position, hexpand2)
        }
    }

    geom_target <- if (is.function(object$geom_fun)) object$geom_fun else object$geom
    lyr_proto <- .probe_layer_proto(geom_target, data = dat, mapping = object$mapping)

    if (.needs_per_tip_group(object, lyr_proto)) {
        grp_res <- .inject_per_tip_group(dat, object$mapping)
        dat <- grp_res$data
        object$mapping <- grp_res$mapping
    } else if (.is_path_layer(object, lyr_proto)) {
        grp_res <- .inject_path_group(dat, object$mapping)
        dat <- grp_res$data
        object$mapping <- grp_res$mapping
    }

    if (!identical(object$has_explicit_x, FALSE)) {
        object$mapping <- modifyList(object$mapping, aes(x=!!sym(paste0("new_",xid))))
    }
    if (length(aux_x_cols) > 0L) {
        for (anm in names(aux_x_cols)) {
            new_anm_col <- paste0("new_", anm)
            if (new_anm_col %in% colnames(dat)) {
                remap <- stats::setNames(list(rlang::quo(!!sym(new_anm_col))), anm)
                class(remap) <- "uneval"
                object$mapping <- modifyList(object$mapping, remap)
            }
        }
    }
    params <- c(list(data=dat, mapping=object$mapping, inherit.aes=object$inherit.aes), object$params)
    obj <- do.call(geom_target, params)
    if (inherits(obj, "Layer") && object$geomname %in% c("geom_star", "geom_text")){
        obj$geom <- fruit_angle_geom(obj$geom, object$geomname)
    }
    if (object$axis.params$axis != "none"){
        obj.axis <- build_axis(dat=dat,
                               xid=xid,
                               text=object$axis.params$text,
                               position=object$params$position,
                               axis.params=object$axis.params,
                               axis.dot.params=object$axis.dot.params,
                               y.range = range(plot$data$y, na.rm = TRUE))
        obj <- list(obj, obj.axis)
    }
    if (!is.null(object$grid.params)){
        obj.grid <- build_grid(dat=dat,
                               xid=xid,
                               position=object$params$position,
                               grid.params=object$grid.params,
                               grid.dot.params=object$grid.dot.params,
                               y.range = range(plot$data$y, na.rm = TRUE))
        obj <- list(obj.grid, obj)
    }
    ggplot_add(obj, plot, object_name, ...)
}

.needs_per_tip_group <- function(object, lyr_proto) {
    if (object$geomname %in% c(dodpos, densitypos) || grepl("^geom_density_ridges", object$geomname)) {
        return(TRUE)
    }
    if (!is.null(lyr_proto)) {
        if (inherits(lyr_proto$stat, c("StatBoxplot", "StatYdensity", "StatDensityRidges")) ||
            inherits(lyr_proto$geom, c("GeomBoxplot", "GeomViolin"))) {
            return(TRUE)
        }
    }
    FALSE
}

.is_path_layer <- function(object, lyr_proto) {
    if (object$geomname %in% c("geom_line", "geom_path", "geom_step")) {
        return(TRUE)
    }
    if (!is.null(lyr_proto) &&
        inherits(lyr_proto$geom, "GeomPath") &&
        !inherits(lyr_proto$geom, c("GeomPolygon", "GeomSegment", "GeomCurve"))) {
        return(TRUE)
    }
    FALSE
}

.eval_discrete_mapping_cols <- function(dat, mapping, exclude = c("x", "y", "subset", "group")) {
    nms <- setdiff(names(mapping), exclude)
    out <- list()
    for (nm in nms) {
        val <- tryCatch(rlang::eval_tidy(mapping[[nm]], data = dat), error = function(e) NULL)
        if (!is.null(val) && length(val) == nrow(dat) &&
            (is.character(val) || is.factor(val) || is.logical(val))) {
            out[[nm]] <- addNA(factor(val), ifany = TRUE)
        }
    }
    out
}

.inject_per_tip_group <- function(dat, mapping) {
    if (!is.data.frame(dat) || nrow(dat) == 0L) {
        return(list(data = dat, mapping = mapping))
    }
    factors_list <- list(.tip_y = factor(dat[["y"]]))
    if ("group" %in% names(mapping)) {
        g_val <- tryCatch(rlang::eval_tidy(mapping[["group"]], data = dat), error = function(e) NULL)
        if (!is.null(g_val) && length(g_val) == nrow(dat)) {
            factors_list[[".user_grp"]] <- addNA(factor(g_val), ifany = TRUE)
        }
    } else {
        disc_cols <- .eval_discrete_mapping_cols(dat, mapping)
        if (length(disc_cols) > 0L) {
            factors_list <- c(factors_list, disc_cols)
        }
    }
    dat[[".fruit_group"]] <- if (length(factors_list) == 1L) {
        factors_list[[1L]]
    } else {
        interaction(factors_list, drop = TRUE, lex.order = TRUE)
    }
    mapping <- modifyList(mapping, aes(group = !!sym(".fruit_group")))
    list(data = dat, mapping = mapping)
}

.inject_path_group <- function(dat, mapping) {
    if (!is.data.frame(dat) || nrow(dat) == 0L || "group" %in% names(mapping)) {
        return(list(data = dat, mapping = mapping))
    }
    disc_cols <- .eval_discrete_mapping_cols(dat, mapping)
    if (length(disc_cols) == 0L) {
        if (!anyDuplicated(dat[["y"]])) {
            dat[[".fruit_group"]] <- 1L
        } else {
            dat[[".fruit_group"]] <- factor(dat[["y"]])
        }
        mapping <- modifyList(mapping, aes(group = !!sym(".fruit_group")))
    }
    list(data = dat, mapping = mapping)
}

# Position is a ggproto object shared by reference. Give each plot its own
# horizontal offset without changing the layer supplied by the caller.
.with_hexpand <- function(position, hexpand) {
    parent_pos <- position
    force(parent_pos)
    ggplot2::ggproto(NULL, parent_pos, hexpand = hexpand)
}

##' @method ggplot_add layer_fruits
##' @author Shuangbin Xu
##' @export
ggplot_add.layer_fruits <- function(object, plot, object_name, ...){
    offset <- get_offset(plot$data, object[[1]]$offset)
    if ("xmaxtmp" %in% colnames(plot$data)){
        hexpand2 <- max(abs(plot$data$xmaxtmp), na.rm=TRUE) + offset
    }else{
        hexpand2 <- max(abs(plot$data$x), na.rm=TRUE) + offset
    }
    n = 0
    for (o in object){
        n = n + 1
        if (inherits(o, "fruit_plot")){
            offset.i <- get_offset(plot$data, o$offset)
            if (offset != offset.i && n != 1){
                cli::cli_alert_warning(c("The {.arg offset} argument of {.fun geom_fruit} layers in {.fun geom_fruit_list} is different.", 
                              "Please keep it consistent if you want to display these layers on the same position."))
                hexpand2 <- max(abs(plot$data$x), na.rm=TRUE) + offset.i
            }
            o$params$position <- .with_hexpand(o$params$position, hexpand2)
        }
        plot <- plot + o
        if ("xmaxtmp" %in% colnames(plot$data) && n == 1){
            tmpxmax <- plot$data$xmaxtmp
        }
        if (!"xmaxtmp" %in% colnames(plot$data)){
            tmpxmax <- plot$data$x + hexpand2
        }
    }
    plot$data$xmaxtmp <- tmpxmax
    plot
}

create_text_data <- function(data, origin, newxid, flagrev){
    if (!is.numeric(data[[origin]]) ||
        length(data[[origin]]) <= 1L ||
        sum(diff(data[[origin]])) == diff(range(data[[origin]], na.rm = TRUE))){
        data <- data[!duplicated(data),,drop=FALSE]
    }else{
        if (flagrev){
            data[[origin]] <- rev(data[[origin]])
        }
    }
    return (data)
}

#' @importFrom cli cli_abort
check_plotdata <- function(object, plot){
    tip_mask <- !is.na(plot$data$isTip) & as.logical(plot$data$isTip)
    if (is.null(object$data)){
        object$mapping <- modifyList(object$mapping, aes(y=!!sym("y")))
        object$data <- plot$data[tip_mask, , drop = FALSE]
        object$datanull <- TRUE
    }else if (is.function(object$data)){
        object$data <- object$data(plot$data)
        if (!is.data.frame(object$data)){
            cli_abort("Data function must return a data.frame")
        }
        fn_tip_mask <- if ("isTip" %in% colnames(object$data)) {
            !is.na(object$data$isTip) & as.logical(object$data$isTip)
        } else {
            rep(TRUE, nrow(object$data))
        }
        object$data <- object$data[fn_tip_mask, , drop = FALSE]
        object$mapping <- modifyList(object$mapping, aes(y=!!sym("y")))
        object$datanull <- TRUE
    }else{
        object$datanull <- FALSE
    }
    return (object)
}

get_offset <- function(da, ratio){
    vnum <- da$x
    tmp <- max(vnum, na.rm=TRUE) - min(vnum, na.rm=TRUE)
    tip_mask <- !is.na(da$isTip) & as.logical(da$isTip)
    flag <- da[tip_mask, 'x', drop=TRUE] <= 0
    if (length(flag) > 0L && all(flag, na.rm = TRUE)){
        offset <- -tmp - ratio * tmp
    }else{
        offset <- ratio * tmp
    }
    return(offset)
}

build_new_data <- function(object, plot){
    if (inherits(object$data, "data.frame") && !isTRUE(object$datanull)){
        tip_mask <- !is.na(plot$data$isTip) & as.logical(plot$data$isTip)
        tip_df <- plot$data[tip_mask, , drop = FALSE]

        y_quo <- object$mapping$y
        if (is.null(y_quo)) {
            cli::cli_abort("The {.field y} aesthetic mapping (tip label) is required in {.fn geom_fruit} when {.arg data} is supplied.")
        }
        y_col <- tryCatch(as_name(y_quo), error = function(e) NULL)
        y_vals <- if (!is.null(y_col) && y_col %in% colnames(object$data)) {
            object$data[[y_col]]
        } else {
            rlang::eval_tidy(y_quo, data = object$data)
        }

        reserved_cols <- c("parent", "node", "branch.length", "isTip", "x", "branch", "xmaxtmp")
        orig_cols <- setdiff(colnames(tip_df), reserved_cols)
        commonnames <- intersect(colnames(object$data), orig_cols)
        if (!is.null(y_col)) {
            commonnames <- commonnames[commonnames != y_col]
        }
        if (length(commonnames) > 0L){
            cli::cli_alert_warning(c(
                "The following column names/name: ", paste0(commonnames, collapse=", "),
                " are/is the same to tree data, the tree data column names are : ",
                paste0(orig_cols, collapse=", "), "."
            ))
        }

        ## O(N + M) order-preserving lookup without renaming shared columns to .x/.y (#34)
        idx <- match(as.character(y_vals), as.character(tip_df$label))
        keep <- which(!is.na(idx))
        dat <- object$data[keep, , drop = FALSE]
        matched_idx <- idx[keep]

        dat[["y"]] <- tip_df[["y"]][matched_idx]
        extra_cols <- setdiff(orig_cols, c(colnames(dat), "label", "y"))
        if (length(extra_cols) > 0L) {
            dat[extra_cols] <- tip_df[matched_idx, extra_cols, drop = FALSE]
        }
        aux_y_aes <- intersect(c("yend", "ymin", "ymax"), names(object$mapping))
        if (length(aux_y_aes) > 0L && nrow(dat) > 0L) {
            for (ynm in aux_y_aes) {
                yv <- tryCatch(rlang::eval_tidy(object$mapping[[ynm]], data = dat), error = function(e) NULL)
                if (!is.null(yv) && (is.character(yv) || is.factor(yv))) {
                    y_hit <- match(as.character(yv), as.character(tip_df$label))
                    new_ycol <- paste0(".fruit_", ynm)
                    dat[[new_ycol]] <- tip_df[["y"]][y_hit]
                    remap_y <- stats::setNames(list(rlang::quo(!!sym(new_ycol))), ynm)
                    class(remap_y) <- "uneval"
                    object$mapping <- modifyList(object$mapping, remap_y)
                }
            }
        }
        object$data <- dat
        object$mapping <- modifyList(object$mapping, aes(y=!!sym("y")))
    }
    object$datanull <- NULL
    return(object)
}

## Direction (degrees) of increasing x at each point through the plot's
## coordinate system.  In polar layouts this is the radial direction, which is
## also the direction of the branch that reaches each tip.
fruit_direction_x <- function(coord, panel_params, x, y) {
    out <- rep(NA_real_, length(x))
    ok <- is.finite(x) & is.finite(y)
    if (!any(ok)) {
        return(out)
    }
    r <- range(x[ok], na.rm = TRUE)
    eps <- if (is.finite(diff(r)) && diff(r) > 0) diff(r) / 1e6 else 1e-6
    p0 <- coord$transform(data.frame(x = x[ok], y = y[ok]), panel_params)
    p1 <- coord$transform(data.frame(x = x[ok] + eps, y = y[ok]), panel_params)
    out[ok] <- (atan2(p1$y - p0$y, p1$x - p0$x) * 180 / pi) %% 360
    out
}

fruit_set_angle <- function(data, panel_params, coord, geomname) {
    phi <- fruit_direction_x(coord, panel_params, data$x, data$y)
    if (geomname == "geom_star") {
        data$angle <- 90 - phi
    } else if (geomname == "geom_text") {
        data$angle <- ifelse(phi > 90 & phi < 270, phi - 180, phi)
    }
    data
}

fruit_angle_geom <- function(parent, geomname) {
    parent_geom <- parent
    force(parent_geom)
    ggplot2::ggproto(NULL, parent_geom,
        fruit_geomname = geomname,
        draw_panel = function(self, data, panel_params, coord, ...) {
            data <- fruit_set_angle(data, panel_params, coord,
                                    geomname = self$fruit_geomname)
            parent_geom$draw_panel(data, panel_params, coord, ...)
        }
    )
}

choose_pos <- function(object){
    geomname <- object$geomname
    if (is.character(object$position) && length(object$position) == 1L && object$position == "auto"){
        if (geomname %in% densitypos || grepl("^geom_density_ridges", geomname)){
            pos_use <- position_points_sinax()
        } else if (geomname %in% dodpos){
            pos_use <- position_dodgex()
        } else if (geomname %in% stackpos){
            pos_use <- position_stackx()
        } else {
            geom_target <- if (is.function(object$geom_fun)) object$geom_fun else geomname
            lyr <- .probe_layer_proto(geom_target, data = object$data, mapping = object$mapping)
            pos_proto <- if (!is.null(lyr)) lyr$position else NULL
            if (inherits(pos_proto, "PositionStack")) {
                pos_use <- position_stackx()
            } else if (inherits(pos_proto, "PositionDodge2")) {
                pos_use <- position_dodgex2()
            } else if (inherits(pos_proto, "PositionDodge")) {
                pos_use <- position_dodgex()
            } else if (inherits(pos_proto, "PositionJitterdodge")) {
                pos_use <- position_jitterdodgex()
            } else if (inherits(pos_proto, "PositionJitter")) {
                pos_use <- position_jitterx()
            } else {
                ## Default all identity and extension geoms (geom_line, geom_segment, geom_ribbon, custom geoms)
                pos_use <- position_identityx()
            }
        }
        object$params <- c(object$params, list(position = pos_use))
    }else{
        object$params <- c(object$params, list(position = object$position))
    }
    return(object)
}

dodpos <- c("geom_boxplot", "geom_violin", "geom_boxplot_pattern", 
            "geom_violin_pattern", "geom_boxploth", "geom_violinh")

stackpos <- c("geom_bar", "geom_barh", "geom_bar_pattern", "geom_col", "geom_colh", "geom_col_pattern")

densitypos <- c("geom_density_ridges", "geom_density_ridges2", "geom_density_ridges_gradient")

dodpos <- c(dodpos, paste0(dodpos, "_interactive"))
stackpos <- c(stackpos, paste0(stackpos, "_interactive"))
densitypos <- c(densitypos, paste0(densitypos, "_interactive"))

check_reverse <- function(plot){
    if (!inherits(plot$coordinates, c("CoordPolar", "CoordRadial"))) {
        return(FALSE)
    }
    flag <- vapply(
        plot$scales$scales,
        function(x) {
            inherits(x, "ScaleContinuousPosition") &&
                length(x$aesthetics) > 0L &&
                identical(x$aesthetics[1L], "x")
        },
        logical(1)
    )
    if (length(flag) == 0L || !any(flag)) {
        return(FALSE)
    }
    x_sc <- plot$scales$scales[[which(flag)[1L]]]
    trans_obj <- if (is.function(x_sc$get_transformation)) x_sc$get_transformation() else x_sc$trans
    isTRUE(!is.null(trans_obj) && identical(trans_obj$name, "reverse"))
}
