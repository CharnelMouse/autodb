#' Databases
#'
#' Enhances a \code{\link{relation}} object with foreign key reference
#' information.
#'
#' Unlike \code{\link{relation_schema}} and \code{\link{relation}}, and like
#' \code{\link{database_schema}}, \code{database} is not designed to be
#' vector-like: it only holds a single database. This adheres to the usual
#' package use case, where a single data frame is being analysed at a time.
#' However, it inherits from \code{\link{relation}}, so is vectorised with
#' respect to its relations.
#'
#' As with \code{\link{relation}}, duplicate relations, after ordering by
#' attribute, are allowed, and can be removed with \code{\link{unique}}.
#'
#' References, i.e. foreign key references, are allowed to have different
#' attribute names in the child and parent relations; this can't occur in the
#' output for \code{\link{autoref}} and \code{\link{normalise}}.
#'
#' Subsetting removes any references that involve removed relations.
#' Removing duplicates with \code{\link{unique}} changes references involving
#' duplicates to involve the kept equivalent relations instead. Renaming
#' relations with \code{\link[base:names]{names<-}} also changes their names
#' in the references.
#'
#' @inheritParams database_schema
#' @inheritParams autodb
#' @param relations a \code{\link{relation}} object.
#' @param check a logical, indicating whether to check that \code{relations}
#'   satisfies the foreign key references given in \code{references} before
#'   creating the result. This is redundant if \code{relations} and
#'   \code{references} were constructed based on the same functional
#'   dependencies, such as when using \code{\link{autodb}}. Only set to FALSE if
#'   the references are definitely satisfied: not checking references that
#'   violate the data will result in an invalid database, which will not be
#'   detected until further operated on.
#'
#' @return A \code{database} object, containing \code{relations} with
#'   \code{references} stored in an attribute of the same name. References
#'   are stored with their attributes in the order they appear in their
#'   respective relations.
#' @export
#' @examples
#' rels <- relation(
#'   list(
#'     a = list(
#'       df = data.frame(a = logical(), b = logical()),
#'       keys = list("a")
#'     ),
#'     b = list(
#'       df = data.frame(b = logical(), c = logical()),
#'       keys = list("b", "c")
#'     )
#'   ),
#'   attrs_order = c("a", "b", "c", "d")
#' )
#' db <- database(
#'   rels,
#'   list(list("a", "b", "b", "b"))
#' )
#' print(db)
#' attrs(db)
#' stopifnot(identical(
#'   attrs(db),
#'   lapply(records(db), names)
#' ))
#' keys(db)
#' attrs_order(db)
#' names(db)
#' references(db)
#'
#' # relations can't reference themselves
#' \dontrun{
#'   database(
#'     relation(
#'       list(a = list(df = data.frame(a = 1:5), keys = list("a"))),
#'       c("a", "b")
#'     ),
#'     list(list("a", "a", "a", "a"))
#'   )
#'   database(
#'     relation(
#'       list(a = list(df = data.frame(a = 1:5, b = 6:10), keys = list("a"))),
#'       c("a", "b")
#'     ),
#'     list(list("a", "b", "a", "a"))
#'   )
#' }
#'
#' # an example with references between differently-named attributes
#' print(database(
#'   relation(
#'     list(
#'       citation = list(
#'         df = data.frame(citer = 1:5, citee = 6:10),
#'         keys = list(c("citer", "citee"))
#'       ),
#'       article = list(df = data.frame(article = 1:10), keys = list("article"))
#'     ),
#'     c("citer", "citee", "article")
#'   ),
#'   list(
#'     list("citation", "citer", "article", "article"),
#'     list("citation", "citee", "article", "article")
#'   )
#' ))
#'
#' # inserting data
#' insert(db, data.frame(a = 1L, b = 2L, c = 3L, d = 4L))
#' # data is only inserted into relations where all columns are given...
#' insert(db, data.frame(a = 1L, b = 2L, c = 3L))
#' # and that are listed in relations argument
#' insert(
#'   db,
#'   data.frame(a = 1L, b = 2L, c = 3L, d = 4L),
#'   relations = "b"
#' )
#' # inserted data can't violate keys
#' \dontrun{
#'   insert(
#'     db,
#'     data.frame(a = 1L, b = 1:2)
#'   )
#' }
#' # inserted data can't violate foreign key references
#' \dontrun{
#'   insert(
#'     db,
#'     data.frame(a = 1L, b = 2L, c = 3L, d = 4L),
#'     relations = "a"
#'   )
#' }
#'
#' # vector operations
#' db2 <- database(
#'   relation(
#'     list(
#'       e = list(df = data.frame(a = 1:5, e = 6:10), keys = list("e"))
#'     ),
#'     attrs_order = c("a", "e")
#'   ),
#'   list()
#' )
#' c(db, db2) # attrs_order attributes are merged
#' unique(c(db, db))
#'
#' # subsetting
#' db[1]
#' stopifnot(identical(db[[1]], db[1]))
#' db[c(1, 2, 1, 2)] # replicates the foreign key references
#' c(db[c(1, 2)], db[c(1, 2)]) # doesn't reference between separate copies of db
#' unique(db[c(1, 2, 1, 2)]) # unique() also merges references
#'
#' # another example of unique() merging references
#' db_merge <- database(
#'   relation(
#'     list(
#'       a = list(
#'         df = data.frame(a = logical(), b = logical()),
#'         keys = list("a")
#'       ),
#'       b = list(
#'         df = data.frame(b = logical(), c = logical(), d = logical()),
#'         keys = list("b")
#'       ),
#'       c_d = list(
#'         df = data.frame(c = logical(), d = logical(), e = logical()),
#'         keys = list(c("c", "d"))
#'       ),
#'       a.1 = list(
#'         df = data.frame(a = logical(), b = logical()),
#'         keys = list("a")
#'       ),
#'       b.1 = list(
#'         df = data.frame(b = logical(), c = logical(), d = logical()),
#'         keys = list("b")
#'       )
#'     ),
#'     c("a", "b", "c", "d", "e")
#'   ),
#'   list(
#'     list("a", "b", "b", "b"),
#'     list("b.1", c("c", "d"), "c_d", c("c", "d"))
#'   )
#' )
#' print(db_merge)
#' unique(db_merge)
#'
#' # reassignment
#' # can't change keys included in references
#' \dontrun{keys(db)[[2]] <- list("c")}
#' # can't remove attributes included in keys
#' \dontrun{attrs(db)[[2]] <- list("c", "d")}
#' # can't remove attributes included in references
#' \dontrun{attrs(db)[[1]] <- c("a", "d")}
#' db3 <- db
#' # can change subset of schema, but loses references between altered and
#' # non-altered subsets
#' db3[2] <- database(
#'   relation(
#'     list(d = list(df = data.frame(d = logical(), c = logical()), keys = list("d"))),
#'     attrs_order(db3)
#'   ),
#'   list()
#' )
#' print(db3) # note the schema's name doesn't change
#' # names(db3)[2] <- "d" # this would change the name
#' keys(db3)[[2]] <- list(character()) # removing keys first...
#' # for a database_schema, we could then change the attrs for
#' # the second database. For a created relation, this is not
#' # allowed.
#' \dontrun{
#'   attrs(db3)[[2]] <- c("b", "c")
#'   names(records(db3)[[2]]) <- c("b", "c")
#' }
#'
#' # changing appearance priority for attributes
#' attrs_order(db3) <- c("d", "c", "b", "a")
#' print(db3)
#'
#' # changing relation schema names changes them in references
#' names(db3) <- paste0(names(db3), "_long")
#' print(db3)
#'
#' # reconstructing from components
#' db_recon <- database(
#'   relation(
#'     Map(list, df = records(db), keys = keys(db)),
#'     attrs_order(db)
#'   ),
#'   references(db)
#' )
#' stopifnot(identical(db_recon, db))
#' db_recon2 <- database(
#'   subrelations(db),
#'   references(db)
#' )
#' stopifnot(identical(db_recon2, db))
#'
#' # can be a data frame column
#' data.frame(id = 1:2, relation = db)
#'
#' # setting check = FALSE can give invalid databases
#' chickfds <- discover(ChickWeight)
#' chickschema <- synthesise(chickfds)
#' chickrels <- insert(create(chickschema), ChickWeight)
#' badrefs <- list(list("Time_Chick", "weight", "Chick", "Chick"))
#' # check = TRUE stops on non-satisfied references
#' \dontrun{database(chickrels, badrefs)}
#' # check = FALSE returns an invalid database
#' baddb <- database(chickrels, badrefs, check = FALSE)
#' # only returns an error when further manipulated by certain methods
#' \dontrun{insert(baddb, ChickWeight)}
database <- function(relations, references, check = TRUE) {
  if (!inherits(relations, "relation"))
    stop("relations must be a relation")
  references <- check_valid_reference(references, relations, "relation")

  if (check) {
    relat_errors <- reference_errors(records(relations), references)
    if (length(relat_errors) > 0)
      stop(paste0(
        "relations must satisfy references in schema:\n",
        paste(
          vapply(
            relat_errors,
            refstring,
            character(1)
          ),
          collapse = "\n"
        )
      ))
  }

  database_nocheck(relations, references)
}

database_nocheck <- function(relations, references) {
  structure(
    relations,
    references = references,
    class = c("database", "relation", "list")
  )
}

reference_errors <- function(records, references) {
  references[vapply(
    references,
    \(relat) {
      referrer <- records[[relat[[1]]]][, relat[[2]], drop = FALSE]
      referee <- records[[relat[[3]]]][, relat[[4]], drop = FALSE]
      any(row_violates_reference(referrer, referee))
    },
    logical(1)
  )]
}

row_violates_reference <- function(referrer, referee) {
  # takes only the attributes used in the reference, in matching order

  # need to convert factors into (character) values before comparing
  # child and parent record values, otherwise they are compared using
  # their integer representation, rather than the value that
  # merge and df_join use
  referrer[] <- lapply(referrer, \(x) if (is.factor(x)) as.character(x) else x)
  referee[] <- lapply(referee, \(x) if (is.factor(x)) as.character(x) else x)

  referrer <- df_records(referrer)
  referee <- df_records(referee)
  !is.element(referrer, referee)
}

#' @export
`attrs<-.database` <- function(x, ..., value) {
  rels <- subrelations(x)
  attrs(rels) <- value
  if (any(!reference_valid_attrs(references(x), rels)))
    stop("attrs reassignments must keep attributes used in references")
  database(rels, references(x))
}

#' @export
`attrs_order<-.database` <- function(x, ..., value) {
  rels <- subrelations(x)
  attrs_order(rels) <- value
  database(
    rels,
    references = references(x)
  )
}

#' @export
rename_attrs.database <- function(x, names, ...) {
  new_subrels <- rename_attrs(subrelations(x), names)
  new_refs <- rename_reference_attrs(references(x), attrs_order(x), names)
  database_nocheck(
    new_subrels,
    new_refs
  )
}

#' @export
`keys<-.database` <- function(x, ..., value) {
  rs <- subrelations(x)
  keys(rs, ...) <- value
  database(rs, references(x))
}

#' @export
`records<-.database` <- function(x, ..., value) {
  relations <- subrelations(x)
  records(relations) <- value
  database(relations, references(x))
}

#' @export
`names<-.database` <- function(x, value) {
  check_relation_names(value)
  new_refs <- lapply(
    references(x),
    \(ref) {
      ref[[1]] <- value[[match(ref[[1]], names(x))]]
      ref[[3]] <- value[[match(ref[[3]], names(x))]]
      ref
    }
  )
  attr(x, "names") <- value
  database_nocheck(x, new_refs)
}

#' @exportS3Method
references.database <- function(x, ...) {
  attr(x, "references")
}

#' @export
`references<-.database` <- function(x, value) {
  database(subrelations(x), value)
}

#' @exportS3Method
subrelations.database <- function(x, ...) {
  y <- unclass(x)
  attributes(y) <- NULL
  relation_nocheck(stats::setNames(y, names(x)), attrs_order(x))
}

#' @exportS3Method
unique.database <- function(x, ...) {
  relations <- subrelations(x)
  dups <- which(duplicated(relations))
  if (length(dups) == 0L)
    return(x)
  y <- sort_records(relations)
  dups_prec <- vapply(
    dups,
    \(n) Position(
      \(rs) {
        identical(unname(records(rs)), unname(records(y[[n]]))) &&
          identical(unname(keys(rs)), unname(keys(y[[n]])))
      },
      y
    ),
    integer(1)
  )
  merge_database_relations(x, dups, dups_prec)
}

merge_database_relations <- function(x, to_remove, merge_into, ...) {
  stopifnot(length(to_remove) == length(merge_into))
  relations <- merge_relations(subrelations(x), to_remove, merge_into)
  rels <- merge_reference_referands(
    references(x),
    to_remove,
    merge_into,
    names(x),
    names(relations)
  )
  database(relations, rels)
}

merge_relations <- function(x, to_remove, merge_into, ...) {
  stopifnot(length(to_remove) == length(merge_into))

  for (n in seq_along(to_remove)[to_remove != merge_into]) {
    stopifnot(identical(
      unname(keys(x[[to_remove[[n]]]])),
      unname(keys(x[[merge_into[[n]]]]))
    ))
    stopifnot(identical(
      unname(attrs(x[[to_remove[[n]]]])),
      unname(attrs(x[[merge_into[[n]]]]))
    ))
  }

  x[-to_remove]
}

#' @exportS3Method
c.database <- function(...) {
  lst <- list(...)
  joined_rels <- do.call(c, lapply(lst, subrelations))
  names(joined_rels) <- if (is.null(names(joined_rels)))
    character(length(joined_rels))
  else
    make.unique(names(joined_rels))

  references_list <- lapply(lst, references)
  new_references <- Map(
    rename_reference_relations,
    references_list,
    lapply(lst, names),
    unname(split(
      names(joined_rels),
      rep(factor(seq_along(lst)), lengths(lst))
    ))
  )
  joined_references <- do.call(c, new_references)

  result_lst <- list(joined_rels, joined_references)
  do.call(database_nocheck, result_lst)
}

#' @exportS3Method
insert.database <- function(
  x,
  vals,
  relations = names(x),
  all = FALSE,
  keep_rownames = FALSE,
  digits = getOption("digits"),
  ...
) {
  new_subrelations <- insert(
    subrelations(x),
    vals,
    relations,
    all,
    keep_rownames = keep_rownames,
    digits = digits,
    ...
  )
  insertable <- vapply(
    attrs(x)[relations],
    \(as) all(is.element(as, names(vals))),
    logical(1)
  )
  dfs <- records(new_subrelations)
  affected_refs <- Filter(
    \(ref) ref[[1]] %in% names(insertable)[insertable],
    references(x)
  )
  reference_checks <- reference_errors(dfs, affected_refs)
  if (length(reference_checks)) {
    error_strings <- vapply(
      reference_checks,
      refstring,
      character(1)
    )
    stop(
      "insertion violates ",
      with_number(length(error_strings), "reference", "", "s"),
      ":\n",
      paste(error_strings, collapse = "\n")
    )
  }
  database_nocheck(new_subrelations, references(x))
}

#' @export
`[.database` <- function(x, i) {
  new_relations <- subrelations(x)[i]
  kept_rels <- subset_refs(
    references(x),
    stats::setNames(seq_along(x), names(x))[i],
    names(x),
    names(new_relations)
  )
  database_nocheck(new_relations, kept_rels)
}

#' @export
`[<-.database` <- function(x, i, value) {
  check_reassignment_same_class(value, x)
  full_ind <- stats::setNames(seq_along(x), names(x))[i]
  uniq <- !duplicated(full_ind, fromLast = TRUE)

  uniq_ind <- full_ind[uniq]
  uniq_value <- stats::setNames(value[uniq], names(x)[uniq_ind])
  rel <- subrelations(x)
  rel[uniq_ind] <- subrelations(uniq_value)
  refs <- references(x[setdiff(seq_along(x), uniq_ind)])
  refs <- c(refs, references(uniq_value))
  database(rel, refs)
}

#' @export
`$<-.database` <- function(x, name, value) {
  check_reassignment_same_class(value, x)
  pos <- match(name, names(x))
  if (is.na(pos))
    c(x, stats::setNames(value, name))
  else {
    renamed_value <- stats::setNames(value, name)
    subs <- subrelations(x)
    database(
      append(subs[-pos], subrelations(renamed_value), pos),
      c(
        references(x[-pos]),
        references(renamed_value)
      )
    )
  }
}

#' @exportS3Method
print.database <- function(x, max = 10, ...) {
  cat("database with ")
  print(subrelations(x), max = max, ...)
  print_references(references(x), max)
}

#' @exportS3Method
add_lookup.database <- function(x, as, digits = getOption("digits"), ...) {
  new_rel <- add_lookup(subrelations(x), as, digits = digits, ...)
  added_relnames <- setdiff(names(new_rel), names(x))
  nonadded_lookup_attrs <- setdiff(
    as,
    vapply(keys(new_rel[added_relnames]), `[[`, character(1), 1)
  )
  nonadded_keysets <- lapply(keys(x), intersect, nonadded_lookup_attrs) |>
    lapply(Reduce, f = c, init = character())
  nonadded_keyrels <- lapply(
    nonadded_lookup_attrs,
    \(a) names(nonadded_keysets[vapply(nonadded_keysets, is.element, logical(1), el = a)])
  )

  nonadded_value_sets <- value_sets(x, nonadded_lookup_attrs)
  empty_nonadded_value_set <- lengths(nonadded_value_sets) == 0
  nonadded_values <- lapply(
    nonadded_value_sets,
    \(x) Reduce(c, x) |>
      coarsen_if_float(digits = digits) |>
      unique()
  )
  nonadded_values[empty_nonadded_value_set] <- rep(
    list(logical()),
    sum(empty_nonadded_value_set)
  )
  nonadded_key_value_sets <- Map(
    \(vs, rels) vs[rels],
    nonadded_value_sets,
    nonadded_keyrels
  )
  nonadded_lookup_candidates <- Map(
    \(vs, vals) names(vs)[vapply(vs, setequal, logical(1), vals)],
    nonadded_key_value_sets,
    nonadded_values
  )

  # add FKs for existing relations deemed as lookups
  nonadded_ncand <- lengths(nonadded_lookup_candidates)
  stopifnot(all(nonadded_ncand > 0)) # if zero, .relation added lookup
  if (any(nonadded_ncand > 1))
    stop(paste(
      by_number(sum(nonadded_ncand > 1), "attribute", "", "s"),
      toString(nonadded_lookup_attrs[nonadded_ncand > 1]),
      by_number(sum(nonadded_ncand > 1), "ha", "s", "ve"),
      "multiple lookup candidates"
    ))
  lookups <- as.character(nonadded_lookup_candidates)
  existing_lookup_refs <- lapply(
    setdiff(names(x), lookups),
    \(nm) {
      in_rel <- is.element(nonadded_lookup_attrs, attrs(x)[[nm]])
      rel_as <- nonadded_lookup_attrs[in_rel]
      ref_attrs <- references(x) |>
        Filter(f = \(ref) ref[[1]] == nm) |>
        lapply(\(ref) ref[[2]]) |>
        Reduce(f = c, init = character())
      orphans <- setdiff(rel_as, ref_attrs)
      Map(\(a, p) list(nm, a, p, a), orphans, lookups[match(orphans, rel_as)])
    }
  )

  # add FKs for added lookups
  used_nms <- setdiff(names(new_rel), names(x))
  used_as <- vapply(keys(new_rel[used_nms]), `[[`, character(1), 1)
  new_lookup_refs <- lapply(
    names(x),
    \(nm) {
      in_rel <- is.element(used_as, attrs(x)[[nm]])
      rel_as <- used_as[in_rel]
      lookups <- used_nms[in_rel]
      ref_attrs <- references(x) |>
        Filter(f = \(ref) ref[[1]] == nm) |>
        lapply(\(ref) ref[[2]]) |>
        Reduce(f = c, init = character())
      orphans <- setdiff(rel_as, ref_attrs)
      Map(\(a, p) list(nm, a, p, a), orphans, lookups[match(orphans, rel_as)])
    }
  )

  new_refs <- Reduce(
    c,
    c(existing_lookup_refs, new_lookup_refs),
    init = references(x)
  ) |>
    unname()
  database(new_rel, new_refs)
}
