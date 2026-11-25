read_csv_meta_data <- function(
  x,
  metadata_rows = 12,
  metadata_cols = 1:2,
  interpreter_row = 1,
  comment_row = 11
) {
  message("Using `read_csv_meta_data` from scripts/functions.R")
  file_name <- basename(x)
  metadata <- read_csv(
    x,
    col_names = c("name", "value"),
    n_max = metadata_rows,
    show_col_types = F
  )[, metadata_cols]
  data <- read_csv(x, skip = metadata_rows, show_col_types = F)
  interpreter <- metadata[[interpreter_row, metadata_cols[2]]]

  comment <- metadata[[comment_row, metadata_cols[2]]]

  message(sprintf(
    "Read %s, interpreter %s\n%s",
    file_name,
    interpreter,
    comment
  ))
  guess_round <- str_extract(file_name, "(?<=V)[0-9]")
  message(sprintf("Assigning this to round %s", guess_round))
  return(structure(data, interpreter = interpreter, round = guess_round))
}
check_input_data <- function(
  x,
  check_duplicates,
  compare_columns = c("EFG_1", "EFG_2", "EFG_3")
) {
  message("Using `check_input_data` from scripts/functions.R")
  for (k in check_duplicates) {
    if (any(duplicated(x[[k]]))) {
      message(sprintf("duplicates in %s", k))
    }
  }
  mtx <- combn(compare_columns, 2)
  for (k in 1:ncol(mtx)) {
    if (any(x[[mtx[1, k]]] == x[[mtx[2, k]]], na.rm = T)) {
      message(sprintf(
        "%s duplicates between %s and %s",
        sum(x[[mtx[1, k]]] == x[[mtx[2, k]]], na.rm = T),
        mtx[1, k],
        mtx[2, k]
      ))
    }
  }
}

pivot_wide_membership_table <- function(
  xref,
  original_names,
  target_names,
  membership_values,
  expert_name = NULL,
  round_nr = NULL
) {
  message("Using `pivot_wide_membership_table` from scripts/functions.R")
  memb_table <- xref |>
    dplyr::select(
      dplyr::any_of(original_names),
      dplyr::any_of(target_names),
      dplyr::any_of(membership_values)
    ) |>
    tidyr::pivot_longer(
      dplyr::any_of(c(target_names, membership_values)),
      cols_vary = "slowest",
      names_to = c(".value"),
      names_pattern = "([[:alpha:]]+)"
    )

  if (!is.null(expert_name)) {
    memb_table <- mutate(memb_table, expert = expert_name)
  }
  if (!is.null(round_nr)) {
    memb_table <- mutate(memb_table, round = round_nr)
  }
  return(memb_table)
}


clean_membership <- function(x, source, target, action = "filter") {
  message("Using `clean_membership` from scripts/functions.R")
  stopifnot(inherits(x, "membership_tbl"))
  stopifnot(inherits(source, "lookup_tbl"))
  stopifnot(inherits(target, "lookup_tbl"))

  membership <- attr(x, "membership")
  source_id <- attr(x, "source_id")
  target_id <- attr(x, "target_id")
  round_nr <- attr(x, "round")
  interp_name <- attr(x, "interpreter")
  m <- x[[membership]]
  f1 <- is.na(m)
  f2 <- !f1 & (m < 0 | m > 1)

  sid <- x[[source_id]]
  vid <- rlang::sym(attr(source, "id"))
  elig <- rlang::sym(attr(source, "eligible"))
  eid <- dplyr::filter(source, !!elig) |> dplyr::pull(!!vid)
  f3 <- !(sid %in% eid)

  tid <- x[[target_id]]
  vid <- attr(target, "id")
  elig <- attr(target, "eligible")
  eid <- target[[vid]][target[[elig]]]
  f4 <- !(tid %in% eid)

  f5 <- duplicated(x)
  f6 <- duplicated(select(
    x,
    all_of(c(source_id, target_id, interp_name, round_nr))
  ))

  res <- x |> mutate(flag = "")

  if (any(f1)) {
    message(sprintf("Flagged %s records with `NA`", sum(f1)))
    res <- res |>
      mutate(flag = if_else(f1, "NA membership", flag))
  }
  if (any(f2)) {
    message(sprintf("Flagged %s records outside bounds [0,1]", sum(f2)))
    res <- res |>
      mutate(
        flag = if_else(
          f2,
          paste(flag, "membership out of bounds", sep = ";"),
          flag
        )
      )
  }
  if (any(f3)) {
    message(sprintf("Flagged %s records with not eligible source ids", sum(f3)))
    res <- res |>
      mutate(
        flag = if_else(f3, paste(flag, "not eligible source", sep = ";"), flag)
      )
  }
  if (any(f4)) {
    message(sprintf("Flagged %s records with invalid target ids", sum(f4)))
    res <- res |>
      mutate(flag = if_else(f4, paste(flag, "invalid target", sep = ";"), flag))
  }

  if (any(f5)) {
    message(sprintf("Flagged %s duplicated records ", sum(f5)))
    res <- res |>
      mutate(
        flag = if_else(f5, paste(flag, "duplicated record", sep = ";"), flag)
      )
  }
  if (any(f6)) {
    message(sprintf("Flagged %s duplicated assignments ", sum(f6)))
    res <- res |>
      mutate(
        flag = if_else(
          f6,
          paste(flag, "duplicated assignment", sep = ";"),
          flag
        )
      )
  }

  if (action == "filter") {
    res <- dplyr::filter(x, !f1 & !f2 & !f3 & !f4 & !f5 & !f6)
    if (any(f1 | f2 | f3 | f4 | f5 | f6)) {
      message(sprintf(
        "Removed %s records with one or more flags",
        sum(f1 | f2 | f3 | f4 | f5 | f6)
      ))
    } else {
      message("No records removed")
    }
  }
  res
}


## Functions for metadata processing

file_checks <- function(
  x,
  md5sum_file,
  what = c("input", "output"),
  skip_checks = FALSE
) {
  message("using `file_checks` from scripts/functions.R")
  require(stringr)
  require(tools)

  what <- match.arg(what)
  message(sprintf("\nCheck %s %s files:\n", length(x), what))

  # Read lines from the checksum file
  lines <- readLines(md5sum_file)
  lines <- lines[nzchar(lines)] # Remove empty lines

  # Split each line into the expected hash and the relative file path
  expected_hashes <- sub("\\s+.*$", "", lines)
  file_names <- sub("^[0-9a-fA-F]+\\s+\\*?", "", lines)

  # Create a summary data frame
  md5hash <- data.frame(
    file_path = file_names,
    expected = tolower(expected_hashes)
  )
  root_path <- here::here()
  rel_path <- str_replace(x, root_path, "") |> str_replace("^/", "")

  results <- tibble(
    shortname = names(x),
    file_name = basename(x),
    size = file.size(x),
    md5sum = md5sum(x),
    file_path = rel_path
  ) |>
    left_join(md5hash, by = "file_path") |>
    transmute(
      shortname,
      file_name,
      md5sum,
      expected,
      check = if_else(md5sum == expected, "Ok", "Not Ok :("),
      size,
      file_path
    )

  message(sprintf(
    "\n\tCheck completed %s/%s files matched\n\n",
    sum(results$check %in% "Ok"),
    length(x)
  ))
  if (what == "input") {
    if (any(!results$check %in% "Ok")) {
      message(
        c(
          "Wait! Something is wrong!",
          "\tFiles missing or their content changed since last run",
          "\tCheck inputs and recalculate md5sum if needed!"
        )
      )
      if (!skip_checks) {
        print(results)
        stop(
          "You should not continue until you fix the input files"
        )
      }
    } else {
      message(
        c(
          "All files match expected md5sum hash",
          "\tThis is good for reproducibility!"
        )
      )
    }
  }
  if (what == "output") {
    if (any(results$check %in% "Ok")) {
      message(c(
        "Some outputs match expected values"
      ))
      if (!skip_checks) {
        print(results)
        stop(
          "Stopping here to avoid overwriting!\n\tIf you want to rerun the analysis, remove older files."
        )
      } else {
        message(c(
          "\tThis is good news for reproducibility!",
          "\tCheck inputs and outputs to make sure they are consistent."
        ))
      }
    }
  }
  return(results)
}
