#' Parse an R filter string
#'
#' This is used internally in the CPP code
#'
#' @return the parsed R filter
#'
#' @examples
#' .emr_filter("f > 1")
#'
#' @keywords internal
#' @export
.emr_filter <- function(filter) {
    .emr_check_filter_expr(filter)
    eval(parse(text = sprintf("substitute(%s)", filter)))
}

.emr_check_filter_expr <- function(filter) {
    if (!is.null(filter) && !is.symbol(filter) && (!is.character(filter) || length(filter) != 1 || is.na(filter) || !nzchar(trimws(filter)))) {
        stop("'filter' must be a string with a filter expression", call. = FALSE)
    }
}

.emr_filter.get <- function(filterstr) {
    if (!emr_filter.exists(filterstr)) {
        stop(sprintf("Filter %s does not exist", filterstr), call. = FALSE)
    }

    filter <- get("EMR_FILTERS", envir = .naryn)[[filterstr]]

    if (!is.null(filter$logical)) {
        filter$src <- filter$logical$src
        filter$val <- filter$logical$val
        filter$operator <- filter$logical$operator
    }

    filter$logical <- NULL
    filter$vtrack <- NULL

    filter
}

# Sets src, val and operator of a filter on a logical track (kept in
# filter.var$logical) to the ones which should be applied on the source track
.emr_filter_set_logical <- function(filter.var) {
    logical <- filter.var$logical
    ltrack_info <- emr_track.logical.info(logical$src)
    val <- logical$val
    operator <- logical$operator
    src <- ltrack_info$source

    # a logical track without values is only an alias. Invalid combinations of
    # operator and val are left as they are in order to fail in the C++ code
    if (!is.null(ltrack_info$values) &&
        (operator == "=" || (operator %in% c("<", "<=", ">", ">=") && length(val) == 1))) {
        # the values for a filter on a logical track
        # are the intersection between the logical
        # track's values, and the values requested
        # to be filtered. which are then applied on
        # the source track.
        if (operator != "=") {
            val <- ltrack_info$values[which(match.fun(operator)(.emr_float(ltrack_info$values), .emr_float(val)))]
            operator <- "="
        } else if (is.null(val)) {
            val <- ltrack_info$values
        } else {
            val <- unique(val[.emr_float(val) %in% .emr_float(ltrack_info$values)])
        }

        # when the user requests a filter with values
        # outside the scope of the logical track, we
        # need to simulate a filter which excludes
        # all the data points in the track: NaN is
        # not equal to any value.
        if (length(val) == 0) {
            val <- NaN
        }
    }

    filter.var[c("src", "val", "operator")] <- list(src, val, operator)
    filter.var
}

.emr_parse_exprs <- function(expr) {
    res <- c()
    .emr_check_filter_expr(expr)

    if (!is.null(expr)) {
        res <- all.vars(as.list(parse(text = expr))[[1]])
    }
    return(res)
}

# Whether one of the named filters in a parsed filter expression has keepref
.emr_filter_keepref <- function(filter) {
    any(purrr::map_lgl(all.vars(filter), ~ emr_filter.exists(.x) && isTRUE(emr_filter.info(.x)$keepref)))
}

.extract_vtrack_filters <- function(vtracks, iterator, keepref, stime, etime, env) {
    # if the iterator is the same as the virtual track iterator and the
    # virtual track has a filter, we can optimize the extract call by applying
    # that filter. This holds only when all the virtual tracks have such a filter and
    # look at the point of the iterator itself (no time.shift or id.map). A filter with keepref may pass
    # only at another reference of the same time, whose record the virtual track sees as well, and without the
    # references its negation may fail where some of the records pass.
    # In the future we would want to add another optimization and apply the original iterator
    # filters, excluding those which are virtual tracks.
    vtrack_filters <- vtracks %>%
        purrr::keep(~
            !is.null(emr_vtrack.info(.x)$filter) &&
                is.null(emr_vtrack.info(.x)$time_shift) &&
                is.null(emr_vtrack.info(.x)$id_map) &&
                is.character(iterator) &&
                is.character(emr_vtrack.info(.x)$src) &&
                iterator == emr_vtrack.info(.x)$src &&
                # these functions have a value also where the filter does not pass
                !tolower(emr_vtrack.info(.x)$func %||% "") %in% c("exists", "size") &&
                !.emr_filter_keepref(emr_vtrack.info(.x)$filter)) %>%
        purrr::map_chr(~ paste(deparse(emr_vtrack.info(.x)$filter), collapse = " "))

    if (length(vtrack_filters) == length(vtracks)) {
        extract_filter <- paste(glue::glue("({vtrack_filters})"), collapse = " | ")
    } else {
        extract_filter <- NULL
    }

    # called from the environment of the query, as the filter of a virtual track may name a table there
    vtrack_filters_result <- do.call(
        emr_extract,
        list(vtracks, iterator = iterator, keepref = keepref, stime = stime, etime = etime, filter = extract_filter, names = vtracks),
        quote = TRUE, envir = env
    )

    return(vtrack_filters_result)
}

# A filter without 'val' on a virtual track selects the points at which the virtual track has at least one record:
# records of its source that pass its params, filter, id.map and keepref, in the window of the time shifts of
# both. The function of the virtual track matters only for 'val'.
#
# The virtual track has to be extracted at the points of the iterator when the filter has 'val', or when the
# virtual track has a filter or an id map. In the other cases a filter on the source of the virtual track
# selects the same points.
.emr_should_extract_filter <- function(name, filter, vtrack) {
    if (isTRUE(filter$keepref) && any(filter$time_shift != 0)) {
        stop(sprintf("Filter %s: 'time.shift' is not allowed when keepref is 'TRUE'", name), call. = FALSE)
    }

    res <- !is.null(filter$val) || !is.null(vtrack$filter) || !is.null(vtrack$id_map)

    # the virtual track is extracted only at the points of the iterator, so the
    # values of the expiration window are not known
    if (!is.null(filter$expiration) && (res || isTRUE(filter$keepref))) {
        stop(sprintf("Filter %s: 'expiration' cannot be used with a virtual track together with 'val' or 'keepref', or when the virtual track has a filter or an id.map", name), call. = FALSE)
    }

    res
}

# Whether the time shift of a filter is a window and not a single hour
.emr_is_time_window <- function(time_shift) {
    length(unique(time_shift)) > 1
}

# The part of a virtual track which determines the points that a filter without 'val' selects
.emr_vtrack_records <- function(filter, vtrack) {
    if (is.null(filter$time_shift) || is.null(vtrack$time_shift)) {
        time_shift <- filter$time_shift %||% vtrack$time_shift
    } else {
        time_shift <- rep_len(sort(filter$time_shift), 2) + rep_len(sort(vtrack$time_shift), 2)
    }

    list(
        time_shift = time_shift,
        # params of the other functions are values
        params = if (!identical(tolower(vtrack$func), "quantile")) vtrack$params,
        # references cannot be compared in a time window
        keepref = (isTRUE(filter$keepref) || vtrack$keepref) &&
            !any(time_shift != 0) && is.null(vtrack$id_map$time.shift) && is.null(filter$expiration)
    )
}

# Records of the source of a virtual track with a missing value, which all the functions of virtual tracks skip
.emr_vtrack_nan_records <- function(vtrack, stime, etime, env) {
    src <- vtrack$src
    if (!is.null(vtrack$params)) {
        return(NULL)
    }

    if (is.character(src)) {
        # the hours at which the virtual track looks
        shift <- range(vtrack$time_shift %||% 0) + range(vtrack$id_map$time.shift %||% 0)
        max_hour <- 2^24 - 2
        scope <- pmin(pmax(c(stime %||% 0, etime %||% max_hour) + shift, 0), max_hour)
        records <- do.call(
            emr_screen,
            list(
                sprintf("is.nan(%s)", src),
                iterator = src, keepref = TRUE, stime = scope[1], etime = scope[2],
                filter = if (!is.null(vtrack$filter)) paste(deparse(vtrack$filter), collapse = " ")
            ),
            quote = TRUE, envir = env
        )
    } else {
        records <- src[[1]][is.na(src[[1]]$value), ]
    }

    if (NROW(records) > 0) {
        records$value <- 0
        records
    }
}

.emr_detect_vtrack_filters <- function(filter) {
    parsed_filters <- .emr_parse_exprs(filter)

    vtrack_filters <- purrr::keep(parsed_filters, ~ {
        emr_filter.exists(.x) &&
            is.character(emr_filter.info(.x)$src) &&
            emr_vtrack.exists(emr_filter.info(.x)$src)
    })

    # look for vtrack names that were given as a filter
    explicit_vtracks <- purrr::keep(parsed_filters, emr_vtrack.exists)

    return(list(vtrack_filters = vtrack_filters, explicit_vtracks = explicit_vtracks))
}

#' The function overrides the filters which are applied on vtracks,
#' It uses the queries iterator to extract the vtrack expression and
#' creates a new operator filter based on the extract result.
#' The function returns the original information of filters passed
#' as a named list with the 'new' and 'updated' filters that were created / changed
#' during the operation. This list can be later sent to .emr_recreate_vtrack_filters,
#' which, as the name suggests, removes the 'new' filters and restores the 'updated'
#' filters to their original state.
#'
#' @noRd
.emr_gen_vtrack_filters <- function(filter, iterator, keepref, stime, etime, env = parent.frame(2)) {
    force(env)
    query_vt_f <- .emr_detect_vtrack_filters(filter)
    vtrack_filters <- query_vt_f$vtrack_filters
    explicit_vtracks <- query_vt_f$explicit_vtracks

    orig_vt_filters <- vtrack_filters %>%
        purrr::map(~ {
            info <- emr_filter.info(.x)
            info$filter <- .x
            return(info)
        })

    vtrack_filters <- c(vtrack_filters, explicit_vtracks)

    # filters we want to remove after the operation is finished
    rm_filters <- purrr::discard(explicit_vtracks, emr_filter.exists)

    orig_filters <- list(new = rm_filters, updated = orig_vt_filters)

    orig_vtracks <- names(.naryn$EMR_VTRACKS)
    on.exit(purrr::walk(setdiff(names(.naryn$EMR_VTRACKS), orig_vtracks), emr_vtrack.rm))

    tryCatch(
        {
            # create a filter with the same name as the virtual track
            purrr::walk(explicit_vtracks, ~ {
                .create_named_filter(filter = .x, src = .x)
            })

            vtrack_filters_to_extract <- purrr::keep(vtrack_filters, ~ {
                filter_i <- emr_filter.info(.x)
                .emr_should_extract_filter(.x, filter_i, emr_vtrack.info(filter_i$src))
            })

            other_vtrack_filters <- setdiff(vtrack_filters, vtrack_filters_to_extract)

            if (length(vtrack_filters_to_extract) > 0 && is.null(iterator)) {
                stop("Please specify an iterator. NULL iterator is not allowed when there are filters on vtracks.")
            }

            # Extract a temporary virtual track. Without 'val' it has a value wherever there is a record, and with
            # 'val' it looks at the hour of the filter. Only a time window with 'val' is left to the new filter.
            vtracks <- purrr::map_chr(vtrack_filters_to_extract, ~ {
                filter_i <- emr_filter.info(.x)
                use_values <- !is.null(filter_i$val)
                if (use_values && (.emr_is_time_window(filter_i$time_shift) || !any(filter_i$time_shift != 0))) {
                    return(filter_i$src)
                }
                vtrack <- .emr_vtrack.get(filter_i$src, adjust_logical = FALSE)
                records <- .emr_vtrack_records(filter_i, vtrack)
                vtrack[c("time_shift", "keepref")] <- records[c("time_shift", "keepref")]
                if (!use_values) {
                    vtrack[c("func", "params")] <- list(NULL, records$params)
                }
                name <- random_filter_name("tmp_vtrack_")
                .naryn$EMR_VTRACKS[[name]] <- vtrack
                name
            })

            # the records whose value is missing are extracted as another virtual track
            nan_vtracks <- purrr::map2(vtrack_filters_to_extract, vtracks, ~ {
                vtrack <- .emr_vtrack.get(.y, adjust_logical = FALSE)
                if (is.null(emr_filter.info(.x)$val) && !is.null(records <- .emr_vtrack_nan_records(vtrack, stime, etime, env))) {
                    vtrack[c("src", "filter", "logical")] <- list(list(records, FALSE), NULL, NULL)
                    name <- paste0(.y, "_nan")
                    .naryn$EMR_VTRACKS[[name]] <- vtrack
                    name
                }
            })

            if (length(vtracks) > 0) {
                vtrack_filters_result <- .extract_vtrack_filters(unique(c(vtracks, unlist(nan_vtracks))), iterator, keepref, stime, etime, env)
                for (nan_vtrack in unlist(nan_vtracks)) {
                    vtrack <- sub("_nan$", "", nan_vtrack)
                    vals <- vtrack_filters_result[[vtrack]]
                    vtrack_filters_result[[vtrack]] <- ifelse(is.na(vals), vtrack_filters_result[[nan_vtrack]], vals)
                }
            }

            # create new filters based on the extraction result
            purrr::walk2(vtrack_filters_to_extract, vtracks, ~ {
                orig_filter <- emr_filter.info(.x)
                use_values <- !is.null(orig_filter$val) # we use the values only if the original filter had values
                time_shift <- if (use_values && .emr_is_time_window(orig_filter$time_shift)) orig_filter$time_shift

                .create_named_filter(
                    filter = .x,
                    src = vtrack_filters_result %>% dplyr::select(id, time, ref, value = !!.y) %>% na.omit(),
                    keepref = is.null(time_shift), # these are the points of the iterator itself
                    time.shift = time_shift,
                    val = orig_filter$val,
                    operator = orig_filter$operator,
                    use_values = use_values
                )
            })

            # the rest of the filters are applied on the source of the virtual track
            purrr::walk(other_vtrack_filters, ~ {
                orig_filter <- emr_filter.info(.x)
                vtrack <- emr_vtrack.info(orig_filter$src)
                records <- .emr_vtrack_records(orig_filter, vtrack)
                src <- vtrack$src
                val <- records$params

                if (is.character(src)) {
                    val <- if (!is.null(val)) as.numeric(val)
                } else {
                    src <- src[[1]]
                    if (!is.null(val)) {
                        src <- src[.emr_float(src$value) %in% .emr_float(val), ]
                    }
                    src <- unique(src[, intersect(c("id", "time", if (records$keepref) "ref"), colnames(src)), drop = FALSE])
                    val <- NULL
                }

                .create_named_filter(.x,
                    src = src,
                    keepref = records$keepref,
                    time.shift = records$time_shift,
                    val = val,
                    expiration = orig_filter$expiration
                )
            })
        },
        error = function(cond) {
            .emr_recreate_vtrack_filters(orig_filters)
            stop(cond)
        }
    )

    return(orig_filters)
}

#' The function receives the output of .emr_gen_vtrack_filters
#' and reverts the filters to their old, original form.
#'
#' @noRd
.emr_recreate_vtrack_filters <- function(orig_filters) {
    purrr::walk(orig_filters$new, emr_filter.rm)

    purrr::walk(orig_filters$updated, ~ {
        .emr_filter.create(
            filter = .x$filter,
            src = .x$src,
            keepref = .x$keepref,
            time.shift = .x$time_shift,
            val = .x$val,
            expiration = .x$expiration,
            operator = .x$operator,
            use_values = .x$use_values
        )
    })
}


#' Generate a default name for a naryn filter
#'
#' Generate a default name for a naryn filter
#'
#' Given filter parameters, generate a name with the following format:
#' "f_(src).kr(keepref).vals_(val).ts_(time.shift).exp_(expiration).op_(operator)"
#' Where for 'val' and 'time.shift' the values are separated by an
#' underscore.
#'
#' If \code{time.shift}, \code{val} or \code{expiration} are
#' \code{NULL} - their section would not appear in the generated name.
#'
#'
#' @inheritParams emr_filter.create
#'
#' @return a default name for the filter
#'
#' @seealso \code{\link{emr_filter.create}}
#' @keywords ~filter
#'
#' @examples
#'
#' emr_db.init_examples()
#' emr_filter.name("dense_track", time.shift = c(2, 4))
#' @export
emr_filter.name <- function(src, keepref = FALSE, time.shift = NULL, val = NULL, expiration = NULL, operator = "=") {
    if (missing(src)) {
        stop("Usage: emr_filter.name(src, keepref = FALSE, time.shift = NULL, val = NULL, expiration = NULL)", call. = FALSE)
    }

    if (!is.character(src)) {
        stop("Cannot generate automatic filter name when source is a data.frame", call. = FALSE)
    }

    src_str <- get_src_str(src)
    keepref_str <- get_keepref_str(keepref)
    val_str <- get_val_str(val)
    time_shift_str <- get_time_shift_str(time.shift)
    expiration_str <- get_expiration_str(expiration)
    operator_str <- get_operator_str(operator)

    filter_name <- glue::glue("f_{src_str}{keepref_str}{val_str}{time_shift_str}{expiration_str}{operator_str}")

    filter_name <- gsub("-", "minus", filter_name)
    filter_name <- gsub("\\.$", "", filter_name)

    return(as.character(filter_name))
}


#' Create a filter from an automatically generated name
#'
#' @param filter name of a filter automatically generated by \code{emr_filter.name}. Can be a vector of filter names.
#'
#' @seealso \code{\link{emr_filter.create}}, \code{\link{emr_filter.create_from_name}}
#' @keywords ~filter
#'
#' @return name of the filter
#'
#' @examples
#' emr_db.init_examples()
#' name <- emr_filter.name("dense_track", time.shift = c(2, 4))
#' emr_filter.create_from_name(name)
#' @export
emr_filter.create_from_name <- function(filter) {
    if (missing(filter)) {
        stop("Usage: emr_filter.create_from_name(filter)", call. = FALSE)
    }

    if (length(filter) > 1) {
        return(purrr::map_chr(filter, emr_filter.create_from_name))
    }

    # src
    parsed_str <- stringr::str_match(filter, "f_(.+)\\.kr")
    src <- parsed_str[, 2]

    # keepref
    parsed_str <- stringr::str_match(filter, glue::glue("{parsed_str[, 1]}([TF])"))
    keepref <- as.logical(parsed_str[, 2])
    if (is.na(keepref)) {
        stop("Couldn't find keepref. Did you create the name using emr_filter.name?", call. = FALSE)
    }

    # vals
    vals_str <- stringr::str_match(filter, glue::glue("{parsed_str[, 1]}\\.vals_(.+)(?=\\.ts)"))

    if (is.na(vals_str[, 2])) {
        vals_str <- stringr::str_match(filter, glue::glue("{parsed_str[, 1]}\\.vals_(.+)(?=\\.exp)"))
    }
    if (is.na(vals_str[, 2])) {
        vals_str <- stringr::str_match(filter, glue::glue("{parsed_str[, 1]}\\.vals_(.+)(?=\\.op)"))
    }
    if (is.na(vals_str[, 2])) {
        vals_str <- stringr::str_match(filter, glue::glue("{parsed_str[, 1]}\\.vals_(.+)$"))
    }

    if (is.na(vals_str[, 2])) {
        val <- NULL
    } else {
        parsed_str <- vals_str
        val <- stringr::str_split(vals_str[, 2], "_")[[1]]
        val <- gsub("minus", "-", val)
        val <- as.numeric(val)
        if (any(is.na(val))) {
            stop("Couldn't parse values. Did you create the name using emr_filter.name?", call. = FALSE)
        }
    }

    # time shift
    ts_str <- stringr::str_match(filter, glue::glue("{parsed_str[, 1]}\\.ts_(.+)(?=\\.exp)"))
    if (is.na(ts_str[, 2])) {
        ts_str <- stringr::str_match(filter, glue::glue("{parsed_str[, 1]}\\.ts_(.+)(?=\\.op)"))
    }
    if (is.na(ts_str[, 2])) {
        ts_str <- stringr::str_match(filter, glue::glue("{parsed_str[, 1]}\\.ts_(.+)$"))
    }
    if (is.na(ts_str[, 2])) {
        time.shift <- NULL
    } else {
        parsed_str <- ts_str
        time.shift <- stringr::str_split(ts_str[, 2], "_")[[1]]
        time.shift <- gsub("minus", "-", time.shift)
        time.shift <- as.numeric(time.shift)
        if (any(is.na(time.shift))) {
            stop("Couldn't parse time.shift. Did you create the name using emr_filter.name?", call. = FALSE)
        }
    }

    # expiration
    exp_str <- stringr::str_match(filter, glue::glue("{parsed_str[, 1]}\\.exp_([^.]+)(?=\\.op)"))
    if (is.na(exp_str[, 2])) {
        exp_str <- stringr::str_match(filter, glue::glue("{parsed_str[, 1]}\\.exp_(.+)$"))
    }
    if (is.na(exp_str[, 2])) {
        expiration <- NULL
    } else {
        parsed_str <- exp_str
        expiration <- stringr::str_split(exp_str[, 2], "_")[[1]]
        expiration <- gsub("minus", "-", expiration)
        expiration <- as.numeric(expiration)
        if (any(is.na(expiration))) {
            stop("Couldn't parse expiration. Did you create the name using emr_filter.name?", call. = FALSE)
        }
    }

    # operator
    op_str <- stringr::str_match(filter, glue::glue("{parsed_str[, 1]}\\.op_([^.]+)$"))
    if (is.na(op_str[, 2])) {
        operator <- "="
    } else {
        parsed_str <- op_str
        operator <- stringr::str_split(op_str[, 2], "_")[[1]]
        operator <- .str_to_operator(operator)

        if (any(is.na(operator))) {
            stop("Couldn't parse operator. Did you create the name using emr_filter.name?", call. = FALSE)
        }
    }

    emr_filter.create(filter, src = src, keepref = keepref, time.shift = time.shift, val = val, expiration = expiration, operator = operator)
}


#' Creates a new named filter
#'
#' Creates a new named filter.
#'
#' This function creates a new named filter.
#'
#' 'src' can be either a track name, a virtual track name, or an id-time table - data frame with the
#' first columns named "id", "time" and an optional "ref".
#'
#' If 'val' is not 'NULL', the time window of the filter is required to contain
#' at least one value from the vector of 'val' which passes the 'operator' (see below).
#'
#' 'val' is allowed to be used only when 'src' is a name of a track. When val is specified,
#' the filter will filter the i.d, time points by applying the 'operator' argument on the
#' value of the point.
#'
#' If 'expiration' is not 'NULL' and the filter window contains a value at time
#' 't', the existence of previous values in the time window of [t-expiration,
#' t-1] (aka: "expiration window") is checked. If no such values are found in
#' the expiration window, the filter returns 'TRUE', otherwise 'FALSE'.
#'
#' 'expiration' is allowed to be used only when 'src' is a name of a
#' categorical track and 'keepref' is 'FALSE'.
#'
#' 'operator' corresponds to the 'val' argument. The point passes the filter
#' if the point's value passes the operator. For example if the point's value is 4,
#' the operator is "<" and val is 5, the expression evaluated is 4 < 5 (pass).
#' When 'operator' is not "=", 'vals' must exist, and be of length 1.
#'
#' If both 'val' and 'expiration' are not 'NULL' then only values from 'val'
#' vector are checked both in time window and expiration window.
#'
#' When 'src' is a virtual track and 'val' is 'NULL', the filter selects the points
#' at which the virtual track has at least one record: a record of its source that
#' passes its 'params', 'filter', 'id.map' and 'keepref' within its time window. The
#' function of the virtual track does not matter. With 'val' the filter selects the
#' points by the value of the virtual track. In both cases 'time.shift' of the filter
#' is added to the one of the virtual track. An explicit iterator is required if 'val' is
#' used or if the virtual track has a 'filter' or an 'id.map'.
#'
#' When 'val' is used on a virtual track and 'time.shift' is a window of several hours,
#' the virtual track is evaluated only at the points of the iterator between 'stime' and
#' 'etime' of the query, and not at every hour: the filter passes if one of these points in
#' its window has a value from 'val'.
#'
#' Note: 'time.shift' can be used only when 'keepref' is 'FALSE'.
#' Note: \code{c()} is NULL in R, so \code{val=c()} creates
#' a filter which returns all the values of \code{src}. Any other empty vector, such as \code{numeric(0)}, is an error.
#'
#' @param filter filter name. If NULL - a name would be generated automatically using \code{emr_filter.name}.
#' @param src source (track name, virtual track name or id-time table). Can be a vector of track names.
#' @param keepref 'TRUE' or 'FALSE'
#' @param time.shift time shift and expansion for iterator time
#' @param val selected values
#' @param expiration expiration period
#' @param operator operator for filtering. Accepts one of: "=", "<", "<=", ">", ">="
#' @return Name of the filter (invisibly, if filter name wasn't generated automatically, otherwise - explicitly)
#' @seealso \code{\link{emr_filter.attr.src}}, \code{\link{emr_filter.ls}},
#' \code{\link{emr_filter.exists}}, \code{\link{emr_filter.rm}}, \code{\link{emr_filter.create_from_name}}
#' @keywords ~filter
#' @examples
#'
#' emr_db.init_examples()
#' emr_filter.create("f1", "dense_track", time.shift = c(2, 4))
#' emr_filter.create("f2", "dense_track", keepref = TRUE)
#' emr_extract("sparse_track", filter = "!f1 & f2")
#' @export emr_filter.create
emr_filter.create <- function(filter, src, keepref = FALSE, time.shift = NULL, val = NULL, expiration = NULL, operator = "=") {
    .emr_check_not_empty(val, "val")
    .emr_filter.create(filter, src, keepref, time.shift, val, expiration, operator)
}

#' This helper function is here in order to obfuscate the \code{use_values} argument
#'
#' @noRd
.emr_filter.create <- function(filter, src, keepref = FALSE, time.shift = NULL, val = NULL, expiration = NULL, operator = "=", use_values = FALSE) {
    if (missing(filter) || missing(src)) {
        stop("Usage: emr_filter.create(filter, src, keepref = FALSE, time.shift = NULL, val = NULL, expiration = NULL)", call. = FALSE)
    }
    .emr_checkroot()
    if (is.character(src) && length(src) > 1 || (!is.null(filter) && length(filter) > 1)) {
        if (is.null(filter)) {
            return(purrr::map_chr(src, ~ .emr_filter.create(filter = NULL, src = .x, keepref = keepref, time.shift = time.shift, val = val, expiration = expiration, operator = operator, use_values = use_values)))
        } else {
            if (length(filter) != length(src)) {
                stop("'filter' and 'src' should have the same length.", call. = FALSE)
            }
            return(purrr::map2_chr(filter, src, ~ .emr_filter.create(filter = .x, src = .y, keepref = keepref, time.shift = time.shift, val = val, expiration = expiration, operator = operator, use_values = use_values)))
        }
    }

    auto_filter <- FALSE
    if (is.null(filter)) {
        filter <- emr_filter.name(src, keepref, time.shift, val, expiration, operator)
        auto_filter <- TRUE
    }

    if (filter != make.names(filter)) {
        stop(sprintf("\"%s\" is not a syntactically valid name for a variable", filter), call. = FALSE)
    }

    if (startsWith(filter, "..emr")) {
        stop("Filters with an '..emr' prefix are reserved for internal 'naryn' usage. Please rename your filter.", call. = FALSE)
    }

    if (emr_track.exists(filter)) {
        stop(sprintf("Track %s already exists (you cannot create a filter named as an existing track)", filter), call. = FALSE)
    }

    if (emr_vtrack.exists(filter)) {
        stop(sprintf("Virtual track %s already exists (you cannot create a filter named as an existing virtual track)", filter), call. = FALSE)
    }

    .create_named_filter(filter, src, keepref, time.shift, val, expiration, operator, use_values)

    if (auto_filter) {
        return(filter)
    } else {
        invisible(filter)
    }
}

.create_named_filter <- function(filter, src, keepref = FALSE, time.shift = NULL, val = NULL, expiration = NULL, operator = "=", use_values = FALSE) {
    if (!exists("EMR_FILTERS", envir = .naryn)) {
        assign("EMR_FILTERS", list(), envir = .naryn)
    }

    logical <- NULL

    if (is.character(src) && emr_track.logical.exists(src)) {
        logical <- list(src = src, val = val, operator = operator)
    }

    # the C++ code sees only the values which the logical track has
    if (!is.null(logical) && !is.null(val) && !is.numeric(val)) {
        stop(sprintf("Filter %s: 'val' must be a numeric vector", filter), call. = FALSE)
    }

    vtrack <- NULL

    if (is.character(src) && emr_vtrack.exists(src)) {
        if (use_values && is.null(val)) {
            stop("Can not set 'use_values' to TRUE, when 'val' is set to NULL")
        }
        vtrack <- emr_vtrack.info(src)
    }

    var <- list(src = src, time_shift = time.shift, keepref = keepref, val = val, expiration = expiration, logical = logical, operator = operator, vtrack = vtrack, use_values = use_values)
    if (!is.null(vtrack)) {
        .emr_call("emr_check_filter_attr_time_shift", time.shift, .emr_env())
        .emr_should_extract_filter(filter, var, vtrack)
    }
    if (!is.null(logical)) {
        var <- .emr_filter_set_logical(var)
    }

    # filters on vtracks are created lazily on extract
    if (is.null(vtrack)) {
        .emr_call("emr_check_named_filter", var, filter, .emr_env())
        emr_filter.rm(filter)
    }

    .naryn$EMR_FILTERS[[filter]] <- var
}

#' Get or set attributes of a named filter
#'
#' Get or set attributes of a named filter.
#'
#' When only 'filter' argument is used in the call, the functions return the
#' corresponding attribute of the named filter. Otherwise a new attribute value
#' is set.
#'
#' Note: since inter-dependency exists between certain attributes, the
#' correctness of the attributes as a whole can only be verified when the named
#' filter is applied to a track expression.
#'
#' When 'src' is a virtual track 'time.shift' is added to the time shift of the
#' virtual track.
#'
#' For more information about the valid attribute values please refer to the
#' documentation of 'emr_filter.create'.
#'
#' @aliases emr_filter.attr.src emr_filter.attr.keepref
#' emr_filter.attr.time.shift emr_filter.attr.val emr_filter.attr.expiration
#' @param filter filter name.
#' @param src,keepref,time.shift,val,expiration filter attributes.
#' @return None.
#' @seealso \code{\link{emr_filter.create}}
#' @keywords ~filter
#' @examples
#'
#' emr_db.init_examples()
#' emr_filter.create("f1", "dense_track", time.shift = c(2, 4))
#' emr_filter.attr.src("f1")
#' emr_filter.attr.src("f1", "sparse_track")
#' emr_filter.attr.src("f1")
#' @export emr_filter.attr.src
emr_filter.attr.src <- function(filter, src) {
    if (missing(filter)) {
        stop("Usage: emr_filter.attr.src(filter, src)", call. = FALSE)
    }

    filter.var <- get("EMR_FILTERS", envir = .naryn)[[filter]]

    if (is.null(filter.var)) {
        stop(sprintf("Filter \"%s\" does not exist", filter), call. = FALSE)
    }

    is_logical_filter <- !is.null(filter.var$logical)

    if (missing(src)) {
        if (is_logical_filter) {
            return(filter.var$logical$src)
        } else {
            return(filter.var$src)
        }
    } else if (is.character(src) && emr_track.logical.exists(src)) {
        emr_filter.rm(filter)

        if (!is_logical_filter) {
            filter.var$logical <- list(val = filter.var$val, operator = filter.var$operator)
        }

        filter.var$logical$src <- src
        filter.var <- .emr_filter_set_logical(filter.var)
    } else {
        if (!(is.character(src) && emr_vtrack.exists(src))) {
            .emr_call("emr_check_filter_attr_src", src, .emr_env())
        }
        emr_filter.rm(filter)
        filter.var$src <- src

        if (is_logical_filter) {
            filter.var$val <- filter.var$logical$val
            filter.var$operator <- filter.var$logical$operator
            filter.var$logical <- NULL
        }
    }

    .naryn$EMR_FILTERS[[filter]] <- filter.var
    return(NULL)
}

#' @export
#'
#' @rdname emr_filter.attr.src
emr_filter.attr.keepref <- function(filter, keepref) {
    if (missing(filter)) {
        stop("Usage: emr_filter.attr.keepref(filter, keepref)", call. = FALSE)
    }

    filter.var <- get("EMR_FILTERS", envir = .naryn)[[filter]]
    if (is.null(filter.var)) {
        stop(sprintf("Filter \"%s\" does not exist", filter), call. = FALSE)
    }

    if (missing(keepref)) {
        filter.var$keepref
    } else {
        if (!is.logical(keepref) || is.na(keepref)) {
            stop("'keepref' parameter must be logical", call. = FALSE)
        }

        .naryn$EMR_FILTERS[[filter]]["keepref"] <- list(keepref)
        return(NULL)
    }
}

#' @export
#'
#' @rdname emr_filter.attr.src
emr_filter.attr.time.shift <- function(filter, time.shift) {
    if (missing(filter)) {
        stop("Usage: emr_filter.attr.time.shift(filter, time.shift)", call. = FALSE)
    }

    filter.var <- get("EMR_FILTERS", envir = .naryn)[[filter]]
    if (is.null(filter.var)) {
        stop(sprintf("Filter \"%s\" does not exist", filter), call. = FALSE)
    }

    if (missing(time.shift)) {
        filter.var$time_shift
    } else {
        .emr_call("emr_check_filter_attr_time_shift", time.shift, .emr_env())
        .naryn$EMR_FILTERS[[filter]]["time_shift"] <- list(time.shift)
        return(NULL)
    }
}

#' @export
#'
#' @rdname emr_filter.attr.src
emr_filter.attr.val <- function(filter, val) {
    if (missing(filter)) {
        stop("Usage: emr_filter.attr.val(filter, val)", call. = FALSE)
    }

    filter.var <- get("EMR_FILTERS", envir = .naryn)[[filter]]
    if (is.null(filter.var)) {
        stop(sprintf("Filter \"%s\" does not exist", filter), call. = FALSE)
    }

    is_logical_filter <- !is.null(filter.var$logical)

    if (missing(val)) {
        if (is_logical_filter) {
            return(filter.var$logical$val)
        } else {
            return(filter.var$val)
        }
    }

    if (!is.null(val) && !is.numeric(val)) {
        stop("'val' parameter must be a numeric vector", call. = FALSE)
    }
    .emr_check_not_empty(val, "val")

    if (is_logical_filter) {
        filter.var$logical["val"] <- list(val)
        .naryn$EMR_FILTERS[[filter]] <- .emr_filter_set_logical(filter.var)
    } else {
        .naryn$EMR_FILTERS[[filter]]["val"] <- unique(list(val))
    }
    return(NULL)
}

#' @export
#'
#' @rdname emr_filter.attr.src
emr_filter.attr.expiration <- function(filter, expiration) {
    if (missing(filter)) {
        stop("Usage: emr_filter.attr.expiration(filter, expiration)", call. = FALSE)
    }

    filter.var <- get("EMR_FILTERS", envir = .naryn)[[filter]]
    if (is.null(filter.var)) {
        stop(sprintf("Filter \"%s\" does not exist", filter), call. = FALSE)
    }

    if (missing(expiration)) {
        filter.var$expiration
    } else {
        .emr_call("emr_check_filter_attr_expiration", expiration, .emr_env())
        .naryn$EMR_FILTERS[[filter]]["expiration"] <- list(expiration)
        return(NULL)
    }
}


#' Checks whether the named filter exists
#'
#' Checks whether the named filter exists.
#'
#' This function checks whether the named filter exists.
#'
#' @param filter filter name
#' @return 'TRUE', if the named filter exists, otherwise 'FALSE'.
#' @seealso \code{\link{emr_filter.create}}, \code{\link{emr_filter.ls}}
#' @keywords ~filter ~exists
#' @examples
#'
#' emr_db.init_examples()
#' emr_filter.create("f1", "dense_track", time.shift = c(2, 4))
#' emr_filter.exists("f1")
#' @export emr_filter.exists
emr_filter.exists <- function(filter) {
    if (missing(filter)) {
        stop("Usage: emr_filter.exists(filter)", call. = FALSE)
    }

    res <- FALSE
    if (exists("EMR_FILTERS", envir = .naryn)) {
        filters <- get("EMR_FILTERS", envir = .naryn)
        res <- !is.null(filters[[filter]])
    }
    res
}


#' Returns the definition of a named filter
#'
#' Returns the definition of a named filter.
#'
#' This function returns the internal representation of a named filter.
#'
#' @param filter filter name
#' @return Internal representation of a named filter.
#' @seealso \code{\link{emr_filter.create}}
#' @keywords ~filter
#' @examples
#'
#' emr_db.init_examples()
#' emr_filter.create("f1", "dense_track", time.shift = c(2, 4))
#' emr_filter.info("f1")
#' @export emr_filter.info
emr_filter.info <- function(filter) {
    if (missing(filter)) {
        stop("Usage: emr_filter.info(filter)", call. = FALSE)
    }

    .emr_filter.get(filter)
}

#' Returns the filter definition of named filters given a filter expression
#'
#' @param filter a filter expression
#'
#' @return a list of named filters
#'
#' @seealso \code{\link{emr_filter.info}}
#' @keywords ~filter
#'
#' @examples
#' emr_db.init_examples()
#' emr_filter.create("f1", "dense_track", time.shift = c(2, 4))
#' emr_filter.create("f2", "dense_track", time.shift = c(2, 4))
#' emr_filter.create("f3", "dense_track", time.shift = c(2, 4))
#' emr_filters.info("f1 | (f2 & f3)")
#'
#' @export
emr_filters.info <- function(filter) {
    filter_names <- unique(.emr_expr_vars(filter))

    filters <- purrr::map(filter_names, emr_filter.info)
    names(filters) <- filter_names

    return(filters)
}


#' Returns a list of named filters
#'
#' Returns a list of named filters.
#'
#' This function returns a list of named filters that exist in current R
#' environment that match the pattern (see 'grep'). If called without any
#' arguments all named filters are returned.
#'
#' @param pattern,ignore.case,perl,fixed,useBytes see 'grep'
#' @return An array that contains the names of filters.
#' If no filter was found, \code{character(0)} would be returned.
#' @seealso \code{\link{grep}}, \code{\link{emr_filter.exists}},
#' \code{\link{emr_filter.create}}, \code{\link{emr_filter.rm}}
#' @keywords ~filter ~ls
#' @examples
#'
#' emr_db.init_examples()
#' emr_filter.create("f1", "dense_track", time.shift = c(2, 4))
#' emr_filter.create("f2", "dense_track", keepref = TRUE)
#' emr_filter.ls()
#' emr_filter.ls("*2")
#' @export emr_filter.ls
emr_filter.ls <- function(pattern = "", ignore.case = FALSE, perl = FALSE, fixed = FALSE, useBytes = FALSE) {
    if (!exists("EMR_FILTERS", envir = .naryn)) {
        return(character(0))
    }

    filters <- get("EMR_FILTERS", envir = .naryn)
    filternames <- names(filters)

    if (!is.list(filters) || (length(filters) && !is.character(filternames)) || length(filters) != length(filternames)) {
        stop("Invalid format of EMR_FILTERS variable.\nTo continue working with filters please remove this variable from the environment.", call. = FALSE)
    }

    if (is.null(filternames)) {
        return(character(0))
    }

    if (pattern != "") {
        sort(grep(pattern, filternames, value = TRUE, ignore.case = ignore.case, perl = perl, fixed = fixed, useBytes = useBytes))
    } else {
        sort(filternames)
    }
}


#' Deletes a named filter
#'
#' Deletes a named filter.
#'
#' This function deletes a named filter from current R environment.
#'
#' @param filter filter name
#' @return None.
#' @seealso \code{\link{emr_filter.create}}, \code{\link{emr_filter.ls}}
#' @keywords ~filter
#' @examples
#'
#' emr_db.init_examples()
#' emr_filter.create("f1", "dense_track", time.shift = c(2, 4))
#' emr_filter.create("f2", "dense_track", keepref = TRUE)
#' emr_filter.ls()
#' emr_filter.rm("f1")
#' emr_filter.ls()
#' @export emr_filter.rm
emr_filter.rm <- function(filter) {
    if (missing(filter)) {
        stop("Usage: emr_filter.rm(filter)", call. = FALSE)
    }

    if (exists("EMR_FILTERS", envir = .naryn)) {
        emr_filters <- get("EMR_FILTERS", envir = .naryn)
        emr_filters[[filter]] <- NULL

        assign("EMR_FILTERS", emr_filters, envir = .naryn)
    }

    return(NULL)
}

#' Clear all filters from the current environment
#'
#' @return None.
#'
#' @examples
#'
#' emr_db.init_examples()
#' emr_filter.create("f1", "dense_track", time.shift = c(2, 4))
#' emr_filter.ls()
#' emr_filter.clear()
#' emr_filter.ls()
#' @export
emr_filter.clear <- function() {
    assign("EMR_FILTERS", list(), envir = .naryn)
    return(NULL)
}
