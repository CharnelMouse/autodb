#' Add foreign key references to a normalised database
#'
#' Adds foreign key references to a \code{\link{relation_schema}} object
#' automatically, replacing any existing references.
#'
#' The method for generating references is simple. First, it finds every link
#' between two relation schemas, where the parent contains all the attributes in
#' one of the child's keys. This can be done separately for all of the child's
#' keys, so there can be multiple links with the same parent and child if
#' \code{single_ref} is \code{TRUE}.
#'
#' Second, any transitive references are removed: if there are link relation
#' pairs a -> b, b -> c, and a -> c, then the latter is transitive, and so is
#' removed. If there is a cyclic reference, e.g. where c -> a, then the choice
#' of which link to remove is arbitrary. Cycles cannot occur in sets of relation
#' schemas resulting from decomposing a single table.
#'
#' @param schema a \code{\link{relation_schema}} object, as given by
#'   \code{\link{synthesise}}.
#' @inheritParams autodb
#'
#' @return A \code{\link{database_schema}} object, containing the given relation
#'   schemas and the created foreign key references.
#' @export
#' @examples
#' rs <- relation_schema(
#'   list(
#'     a_b_c = list(c("a", "b", "c", "d"), list(c("a", "b", "c"))),
#'     a_b = list(c("a", "b", "d"), list(c("a", "b"), c("b", "d")))
#'   ),
#'   letters[1:4]
#' )
#' autoref(rs, single_ref = FALSE)
#' autoref(rs, single_ref = TRUE)
#'
#' # example with relations sharing keys
#' x <- relation_schema(
#'   list(
#'     abc = list(letters[1:3], list(letters[1:3])),
#'     ab = list(letters[1:2], list(letters[1:2])),
#'     ab.1 = list(letters[1:2], list(letters[1:2])),
#'     ab.2 = list(letters[1:2], list(letters[1:2])),
#'     a = list("a", list("a"))
#'   ),
#'   letters[1:3]
#' )
autoref <- function(schema, single_ref = FALSE) {
  references <- calculate_references(schema, single_ref = single_ref)
  references <- unname(Map(
    \(child, parent, attr) list(
      child,
      attr,
      parent,
      attr
    ),
    references$child,
    references$parent,
    references$attr
  ))
  database_schema(schema, references)
}

calculate_references <- function(schema, single_ref = FALSE) {
  keys <- keys(schema)
  attrs <- attrs(schema)
  # find all links for indexes (should be any candidate key instead)
  child_indices <- integer()
  parent_indices <- integer()
  ref_attrs <- list()
  seq_rel <- seq_along(keys)
  for (parent_index in seq_rel) {
    parent_keys <- keys[[parent_index]]
    nonempty_parent_keys <- parent_keys[lengths(parent_keys) > 0L]
    for (child_index in seq_rel[-parent_index]) {
      if (all(lengths(keys[[child_index]]) == 0))
        next
      for (nonempty_parent_key in nonempty_parent_keys) {
        if (all(nonempty_parent_key %in% attrs[[child_index]])) {
          child_indices <- c(child_indices, child_index)
          parent_indices <- c(parent_indices, parent_index)
          ref_attrs <- c(ref_attrs, list(nonempty_parent_key))
          if (single_ref)
            break
        }
      }
    }
  }

  remove_extraneous_references(
    child_indices,
    parent_indices,
    ref_attrs,
    schema
  )
}

remove_extraneous_references <- function(
  child_indices,
  parent_indices,
  ref_attrs,
  schema
) {
  if (length(child_indices) == 0)
    return(list(
      child = character(),
      parent = character(),
      attr = list()
    ))

  # First find cycles based on a single attribute set, i.e. relations that share
  # a key referencing each other.
  unique_ref_attrs <- unique(ref_attrs)
  ref_attrs_groups <- match(ref_attrs, unique_ref_attrs)
  ref_attrs_group_adjacency <- lapply(
    seq_along(unique_ref_attrs),
    function(ref_attrs_index) {
      children_with_ref_attrs <- child_indices[ref_attrs_groups == ref_attrs_index]
      parents_with_ref_attrs <- parent_indices[ref_attrs_groups == ref_attrs_index]
      init <- matrix(
        0L,
        nrow = length(schema),
        ncol = length(schema)
      )

      adjacency <- init
      for (m in seq_along(children_with_ref_attrs)) {
        child <- children_with_ref_attrs[[m]]
        parent <- parents_with_ref_attrs[[m]]
        stopifnot(child != parent)
        adjacency[[child, parent]] <- 1L + adjacency[[child, parent]]
      }
      stopifnot(all(adjacency %in% 0:1))
      # since child != parent, adjacency has zero diagonal
      adjacency > 0L
    }
  )
  ref_attrs_group_cycles <- lapply(
    ref_attrs_group_adjacency,
    function(adjacency) {
      init <- matrix(
        0L,
        nrow = length(schema),
        ncol = length(schema)
      )
      transitive_adjacency <- Reduce(
        `%*%`,
        replicate(nrow(init) - 1L, adjacency, simplify = FALSE),
        init = diag(nrow(init)),
        accumulate = TRUE
      ) |>
        Reduce(f = `+`, init = init)
      can_reach <- transitive_adjacency > 0

      # ncol > 0 by early return, so unique doesn't drop to 0 rows
      communicating_classes <- unique(can_reach & t(can_reach))

      cycle <- rowSums(communicating_classes) > 1
      cycle_count <- sum(cycle)
      stopifnot(
        # cycle elements have current_ref_attrs as key, so at most one cycle
        cycle_count <= 1,
        # other elements are self-references
        all(rowSums(communicating_classes[!cycle, , drop = FALSE]) == 1L)
      )
      if (cycle_count == 0)
        integer()
      else
        which(communicating_classes[cycle, ])
    }
  )

  # There are four ways a reference R.{as} -> S.{as} can be extraneous:
  # 1. R has {as} as a key, so R and S are in a cycle for {as}.
  #    We only keep references in the cycle that form a simple loop, where each
  #    relation refers to the one after it in schema order.
  #    So, R.{as} -> S.{as} is extraneous if S isn't the next relation after R
  #    in that loop.
  # 2. R does not have {as} as a key, but S is in a cycle for {as}.
  #    Then R should only refer to one of the relations in that group, and the
  #    rest are inferred by that group's reference loop.
  #    So, R.{as} -> S.{as} is extraneous if S is not the first relation in that
  #    group by schema order.
  # 3. T is earlier than R, R and T are in a cycle for some {bs}, and T.{as} ->
  #    S.{as}.
  #    There should only be one reference out of a cycle to a given relation
  #    using a given attribute set.
  # 4. T != R, T != S, R.{bs} -> T.{bs} and T.{as} -> S.{as} for some
  #    {bs} > {as}.
  #    If R and T are in a cycle, T < R.
  #    We say that the reference is transitive.
  #    T.{bs} -> S.{bs} may itself be transitive: we go through {as} in
  #    increasing size, so that we can use these transitive references, and
  #    only need to check two-step transitivity.

  prune_order <- order(lengths(unique_ref_attrs))
  for (ref_attrs_index in prune_order) {
    ref_attrs <- unique_ref_attrs[[ref_attrs_index]]
    adjacency <- ref_attrs_group_adjacency[[ref_attrs_index]]
    cycle <- ref_attrs_group_cycles[[ref_attrs_index]]

    # step 1: turn cycles into loops
    adjacency[
      cycle,
      cycle[1L + (seq_along(cycle) %% length(cycle))]
    ] <- (diag(length(cycle)) == 1L)
    # step 2: remove extra references into cycles
    refers_into_cycle <- apply(adjacency[, cycle, drop = FALSE], 1, any)
    for (n in setdiff(which(refers_into_cycle), cycle)) {
      first <- match(TRUE, adjacency[n, cycle])
      adjacency[n, cycle[-first]] <- FALSE
    }
    # step 3: remove references out of cycles
    referred_from_cycle <- apply(adjacency[cycle, , drop = FALSE], 2, any)
    for (m in setdiff(which(referred_from_cycle), cycle)) {
      first <- match(TRUE, adjacency[cycle, n])
      adjacency[cycle[-first], n] <- FALSE
    }
    # step 4: remove anything transitive using attribute supersets, incl. itself,
    # not including transitions involving first superset cycle elements
    # check supersets one at a time to avoid removing both references in
    # a pair where one is needed
    ref_attr_supersets <- vapply(
      unique_ref_attrs,
      strict_subset,
      logical(1),
      sub = ref_attrs
    )
    for (superset_index in rev(which(ref_attr_supersets))) {
      super_adj <- ref_attrs_group_adjacency[[superset_index]]
      super_cycle <- ref_attrs_group_cycles[[superset_index]]
      transition <- (super_adj %*% adjacency) > 0L
      first_in_super_cycle <- apply(
        transition[super_cycle, , drop = FALSE],
        2,
        match,
        x = TRUE
      )
      for (n in setdiff(which(!is.na(first_in_super_cycle)), super_cycle)) {
        transition[super_cycle[first_in_super_cycle[[n]]], n] <- FALSE
      }
      adjacency <- adjacency & !transition
    }

    ref_attrs_group_adjacency[[ref_attrs_index]] <- adjacency
  }
  ref_attrs_group_adjacency_toref <- Map(
    function(adjacency, ref_attrs) {
      wa <- which(adjacency, arr.ind = TRUE)
      list(
        child = wa[, 1],
        parent = wa[, 2],
        attr = rep(list(ref_attrs), nrow(wa))
      )
    },
    ref_attrs_group_adjacency,
    unique_ref_attrs
  )
  Reduce(
    \(x, y) list(
      child = c(x$child, names(schema)[y$child]),
      parent = c(x$parent, names(schema)[y$parent]),
      attr = c(x$attr, y$attr)
    ),
    ref_attrs_group_adjacency_toref,
    init = list(child = character(), parent = character(), attr = list())
  )
}

strict_subset <- function(sub, sup) {
  !setequal(sub, sup) && all(sub %in% sup)
}
