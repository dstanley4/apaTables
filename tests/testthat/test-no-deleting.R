# apaTables never deletes a file itself. Anything that would need deleting is
# written to R's temporary folder, which R removes when the session ends;
# replacing a file is allowed. Examples and tests still clean up the files
# they make in tempdir(), as CRAN expects -- this guard covers only the code
# the package runs. It sees a deleting function named in the code; a name
# passed as a string (do.call("unlink", ...)) or a shell command run through
# system() would not be seen.

deleting_calls <- c("unlink", "file.remove", "file.rename",
                    "file_delete", "dir_delete", "file_move", "dir_move")

calls_a_deleter <- function(f) {
  used <- c(all.names(body(f)),
            unlist(lapply(as.list(formals(f)), all.names)))
  intersect(deleting_calls, used)
}

test_that("the check sees a function that deletes a file", {
  expect_identical(calls_a_deleter(function(x) on.exit(unlink(x))), "unlink")
  expect_identical(calls_a_deleter(function(x) base::file.remove(x)),
                   "file.remove")
  expect_identical(calls_a_deleter(function(x) lapply(x, file.rename)),
                   "file.rename")
  expect_identical(calls_a_deleter(function(x) file.copy(x, "y")), character(0))
})

test_that("no function in apaTables deletes, moves or renames a file", {
  ns <- asNamespace("apaTables")
  fns <- Filter(is.function, mget(ls(ns, all.names = TRUE), envir = ns))
  found <- Filter(length, lapply(fns, calls_a_deleter))
  expect_identical(names(found), character(0))
})
