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
    if (is.numeric(dat[[xid]]) && !all(dat[[xid]]==0)){
        normres <- get_continuous_norm(refdata=plot$data$x, 
                                       data=dat, 
                                       orientation=orientation,
                                       xid=xid, 
                                       position=object$params$position, 
                                       geomname=object$geomname,
                                       ratio=object$pwidth,
                                       nbreak=object$axis.params$nbreak, 
                                       limits = object$axis.params$limits
                                      )
        dat <- normres[[1]]
        newxexpand <- normres[[2]]
    }else{
        if (!is.numeric(dat[[xid]])){
            if (!is.factor(dat[[xid]])){
                dat[[xid]] <- factor(dat[[xid]], levels=sort(unique(as.vector(dat[[xid]]))))
            }
            dat[[paste0(xid,"_bp")]] <- as.numeric(dat[[xid]])
            if (stats::var(as.numeric(dat[[xid]]), na.rm = TRUE) !=0){
                dat[[paste0("new_", xid)]] <- orientation * 
                                              normxy(refnum=plot$data$x, targetnum=dat[[paste0(xid,"_bp")]],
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
    if (object$geomname %in% c(dodpos, densitypos)){
        object$mapping = modifyList(object$mapping, aes(color=factor(!!sym("y"))))
        plot <- plot + new_scale_color()
    }
    object$mapping = modifyList(object$mapping, aes(x=!!sym(paste0("new_",xid))))
    params <- c(list(data=dat, mapping=object$mapping, inherit.aes=object$inherit.aes), object$params)
    obj <- do.call(object$geom, params)
    if (object$geomname %in% c("geom_star", "geom_text")){
        obj$geom <- fruit_angle_geom(obj$geom, object$geomname)
    }
    if (object$axis.params$axis != "none"){
        obj.axis <- build_axis(dat=dat,
                               xid=xid,
                               text=object$axis.params$text,
                               position=object$params$position,
                               axis.params=object$axis.params,
                               axis.dot.params=object$axis.dot.params,
                               y.range = range(plot$data$y))
        obj <- list(obj, obj.axis)
    }
    if (!is.null(object$grid.params)){
        obj.grid <- build_grid(dat=dat,
                               xid=xid,
                               position=object$params$position,
                               grid.params=object$grid.params,
                               grid.dot.params=object$grid.dot.params,
                               y.range = range(plot$data$y))
        obj <- list(obj.grid, obj)
    }
    # because original y is continuous, but y of box plot density plot is discrete
    # to combine them, should map y to group or color, but sometimes group box 
    # or density plot is also a demand, so group should not be mapped, 
    # only left color.
    if (object$geomname %in% c(dodpos, densitypos)){
        .generate_colour_warning(plot)
        obj <- list(obj, scale_color_manual(values=c(rep("black", length(dat$y))), guide="none"), new_scale_color())
    }
    ggplot_add(obj, plot, object_name, ...)
}

# Position is a ggproto object shared by reference. Give each plot its own
# horizontal offset without changing the layer supplied by the caller.
.with_hexpand <- function(position, hexpand) {
    ggplot2::ggproto(NULL, position, hexpand = hexpand)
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
    if (!is.numeric(data[[origin]]) || sum(diff(data[[origin]])) == diff(range(data[[origin]]))){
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
    if (is.null(object$data)){
        object$mapping <- modifyList(object$mapping, aes(y=!!sym("y")))
        object$data <- plot$data[plot$data$isTip,]
                                 #!colnames(plot$data) %in% c("parent", "node", "branch.length", "isTip", "x", "branch"), 
                                 #drop=FALSE]
        object$datanull <- TRUE
    }else if (is.function(object$data)){
        object$data <- object$data(plot$data)
        if (!is.data.frame(object$data)){
            cli_abort("Data function must return a data.frame")
        }
        object$data <- object$data[object$data$isTip,]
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
    flag <- da[da$isTip, 'x',drop=TRUE] <= 0
    if (all(flag)){
        offset <- -tmp - ratio * tmp
    }else{
        offset <- ratio * tmp
    }
    return(offset)
}

build_new_data <- function(object, plot){
    if (inherits(object$data, "data.frame") && !object$datanull){
        origindata <- plot$data[plot$data$isTip, !colnames(plot$data) %in% c("parent", "node", "branch.length", "isTip", "x", "branch")]
        commonnames <- intersect(colnames(object$data), colnames(origindata)) 
        commonnames <- commonnames[commonnames!=as_name(object$mapping$y)]
        if (length(commonnames) > 0){
            cli::cli_alert_warning(c("The following column names/name: ", paste0(commonnames, collapse=", "),
                         " are/is the same to tree data, the tree data column names are : ",
                         paste0(colnames(origindata), collapse=", "), "."))
        }
        #object$data <- merge(origindata, object$data, by.x="label", by.y=as_name(object$mapping$y))
        object$data <- merge(object$data, origindata, by.x=as_name(object$mapping$y), by.y="label")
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
    if (is.character(object$position) && object$position=="auto"){
        if (geomname %in% dodpos){
            object$params <- c(object$params, position=position_dodgex())
        }
        if (geomname %in% idepos){
            object$params <- c(object$params, position=position_identityx())
        }
        if (geomname %in% stackpos){
            object$params <- c(object$params, position=position_stackx())
        }
        if (geomname %in% densitypos){
            object$params <- c(object$params, position=position_points_sinax())
        }
    }else{
        object$params <- c(object$params, position=object$position)
    }
    return(object)
}

dodpos <- c("geom_boxplot", "geom_violin", "geom_boxplot_pattern", 
            "geom_violin_pattern", "geom_boxploth", "geom_violinh")

idepos <- c("geom_dots", "geom_dotsinterval", "geom_pointinterval",
            "geom_slab", "geom_slabinterval", "geom_image", "geom_phylopic",
            "geom_point", "geom_tile", "geom_text", "geom_label", "geom_raster",
            "geom_plot", "geom_table", "geom_star", "geom_symbol", 
            "geom_tile_pattern", "geom_scatterpie",
            "geom_text_repel", "geom_label_repel",
            "geom_msa", "geom_richtext", "geom_ridgeline",
            "geom_ridgeline_gradient")

stackpos <- c("geom_bar", "geom_barh", "geom_bar_pattern", "geom_col", "geom_colh", "geom_col_pattern")

densitypos <- c("geom_density_ridges", "geom_density_ridges2", "geom_density_ridges_gradient")

dodpos <- c(dodpos, paste0(dodpos, "_interactive"))
idepos <- c(idepos, paste0(idepos, "_interactive"))
stackpos <- c(stackpos, paste0(stackpos, "_interactive"))
densitypos <- c(densitypos, paste0(densitypos, "_interactive"))

check_reverse <- function(plot){
    flag <- unlist(lapply(plot$scales$scales, 
                          function(x){
                           inherits(x, "ScaleContinuousPosition") && x$aesthetics[1]=="x"
                          }))
    if (length(flag) == 0L || anyNA(flag) || !all(flag)){return(FALSE)}
    flag <- plot$scales$scales[[which(flag)[1]]]$trans$name=="reverse" && inherits(plot$coordinates, "CoordPolar")
    #flag2 <- inherits(plot$coordinates, "CoordPolar") || inherits(plot$coordinates, "CoordFlip")
    #flag <- flag1 && flag2
    if (is.na(flag)){return(FALSE)}
    return(flag)
}

#' @importFrom utils getFromNamespace
#warning_wrap <- getFromNamespace("warning_wrap", "ggplot2")
#warning_wrap <- function (...) {
#    x = paste0(...)
#    x = paste(strwrap(x), collapse = "\n")
#    warning(x, call. = FALSE)
#}
