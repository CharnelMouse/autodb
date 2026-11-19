describe("autoref", {
  it("returns a valid database_schema", {
    forall(
      gen.relation_schema(letters[1:6], 0, 6),
      autoref %>>%
        with_args(
          expect_valid_database_schema,
          unique = FALSE,
          single_empty_key = FALSE,
          same_attr_name = TRUE,
          single_key_pairs = FALSE
        )
    )
    forall(
      gen.relation_schema(letters[1:6], 0, 6),
      with_args(autoref, single_ref = TRUE) %>>%
        with_args(
          expect_valid_database_schema,
          unique = FALSE,
          single_empty_key = FALSE,
          same_attr_name = TRUE,
          single_key_pairs = TRUE
        )
    )
  })
  it("generates valid schemas with same-attribute-names foreign key references", {
    forall(
      gen.relation_schema(letters[1:4], 0, 6),
      autoref %>>%
        with_args(expect_valid_database_schema, same_attr_name = TRUE)
    )
  })
  it("returns references", {
    schema <- relation_schema(
      list(
        a = list(c("a", "b"), list("a")),
        b = list(c("b", "c"), list("b"))
      ),
      attrs_order = c("a", "b", "c")
    )
    database <- autoref(schema)
    expected_relations <- list(list("a", "b", "b", "b"))
    expect_identical(references(database), expected_relations)
  })
  it("is idempotent", {
    forall(
      gen.relation_schema(letters[1:7], 0, 6),
      expect_biidentical(
        autoref,
        autoref %>>% autoref
      )
    )
  })
  it("returns references that can minimally reproduce all the possible ones", {
    returns_references_that_minimally_reproduce <- function(rs, refstrings) {
      refs <- references(autoref(rs))
      possible <- lapply(
        seq_along(rs),
        function(child) {
          child_attrs <- attrs(rs)[[child]]
          if (all(lengths(keys(rs)[[child]])) == 0)
            return(list())
          lapply(
            setdiff(seq_along(rs), child),
            function(parent) {
              parent_keys <- keys(rs)[[parent]]
              parent_keys[vapply(
                parent_keys,
                \(key) length(key) > 0 && all(key %in% child_attrs),
                logical(1)
              )] |>
                lapply(\(key) list(child, parent, key))
            }
          ) |>
            unlist(recursive = FALSE)
        }
      ) |>
        unlist(recursive = FALSE)
      generated <- refs |>
        lapply(\(ref) list(
          match(ref[[1]], names(rs)),
          match(ref[[3]], names(rs)),
          ref[[4]]
        ))
      implies_possible <- function(rs, generated, possible) {
        implied <- vapply(
          possible,
          \(ref) {
            ref_child <- ref[[1]]
            ref_parent <- ref[[2]]
            ref_attrs <- ref[[3]]

            old <- list()
            new <- list(list(ref_parent, ref_attrs))
            while (
              length(new) > 0 &&
              !is.element(ref_child, children <- vapply(new, `[[`, integer(1), 1))
            ) {
              candidate_children <- setdiff(seq_along(rs), c(old, new))
              candidate_child_attrs <- attrs(rs)[candidate_children]

              new_pairs <- lapply(
                new,
                \(pair) {
                  pair_parent <- pair[[1]]
                  pair_attrs <- pair[[2]]
                  relevant_refs <- generated[vapply(
                    generated,
                    \(new_ref) {
                      new_ref[[2]] == pair_parent &&
                        all(is.element(pair_attrs, new_ref[[3]])) &&
                        all(is.element(new_ref[[3]], attrs(rs)[[ref_child]]))
                    },
                    logical(1)
                  )]
                  lapply(relevant_refs, \(new_ref) list(new_ref[[1]], pair_attrs))
                }
              ) |>
                unlist(recursive = FALSE)
              old <- c(old, new)
              new <- setdiff(new_pairs, old)
            }

            is.element(list(list(ref_child, ref_attrs)), new)
          },
          logical(1)
        )
        implied
      }
      implied <- implies_possible(rs, generated, possible)
      if (!all(implied))
        return(fail(paste(
          "not all implied:",
          toString(vapply(
            possible[!implied],
            \(x) refstring(list(
              names(rs)[[x[[1]]]],
              x[[3]],
              names(rs)[[x[[2]]]],
              x[[3]]
            )),
            character(1)
          ))
        )))
      implying_subsets <- vapply(
        seq_along(generated),
        \(n) all(implies_possible(rs, generated[-n], possible)),
        logical(1)
      )
      if (any(implying_subsets))
        return(fail(paste(
          "not minimal, can remove any of",
          toString(vapply(
            generated[implying_subsets],
            \(x) refstring(list(
              names(rs)[[x[[1]]]],
              x[[3]],
              names(rs)[[x[[2]]]],
              x[[3]]
            )),
            character(1)
          ))
        )))
      succeed()
    }
    forall(
      gen.relation_schema(letters[1:6], 0, 6) |>
        gen.with(\(rs) {
          refs <- references(autoref(rs))
          list(rs, vapply(refs, refstring, character(1)))
        }),
      returns_references_that_minimally_reproduce,
      curry = TRUE
    )

    rs <- relation_schema(
      list(
        abcd = list(c("a", "b", "c", "d"), list(c("a", "b", "c", "d"))),
        abc = list(c("a", "b", "c"), list(c("a", "b", "c"))),
        ab = list(c("a", "b"), list(c("a", "b"))),
        ab.1 = list(c("a", "b"), list(c("a", "b"))),
        a = list(c("a"), list("a"))
      ),
      letters[1:4]
    )
    returns_references_that_minimally_reproduce(rs, NULL)
  })
  it("can return multiple references between tables", {
    rs <- relation_schema(
      list(
        a_b_c = list(c("a", "b", "c", "d"), list(c("a", "b", "c"))),
        a_b = list(c("a", "b", "d"), list(c("a", "b"), c("b", "d")))
      ),
      letters[1:4]
    )
    ds <- autoref(rs)
    expect_setequal(
      references(ds),
      list(
        list("a_b_c", c("a", "b"), "a_b", c("a", "b")),
        list("a_b_c", c("b", "d"), "a_b", c("b", "d"))
      )
    )
    ds2 <- autoref(rs, single_ref = TRUE)
    expect_setequal(
      references(ds2),
      list(
        list("a_b_c", c("a", "b"), "a_b", c("a", "b"))
      )
    )
  })
})
