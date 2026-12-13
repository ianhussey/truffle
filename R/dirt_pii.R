#' Add Personal Information
#'
#' Adds columns with (fictional) personal information, such as names, email
#' addresses and IP addresses, which must be removed before data can be
#' shared. Names are drawn from a small pool of common first and last names,
#' email addresses use the reserved domain `example.com`, and IP addresses
#' come from the ranges reserved for documentation (RFC 5737), and phone
#' numbers use the 555-0100 to 555-0199 range reserved for fiction, so no real person or
#' device is identified.
#'
#' @param .data A data frame.
#' @param fields Which columns to add, from `"name"`, `"email"`, `"ip"` and
#'   `"phone"`. Default all but `"phone"`.
#' @param seed Optional integer seed for reproducibility, passed to
#'   [set.seed()]. Like `set.seed()`, it changes the global random state;
#'   the default `NULL` leaves the random state alone. See
#'   [truffle-package] for the argument conventions.
#'
#' @return `.data` with the new columns placed after `id` (or first), as
#'   survey exports usually do.
#' @examples
#' dirt_pii(data.frame(id = 1:5, x = 1:5), seed = 1)
#' @export
dirt_pii <- function(.data, fields = c("name", "email", "ip"), seed = NULL) {
  stopifnot(is.data.frame(.data))
  fields <- match.arg(fields, c("name", "email", "ip", "phone"), several.ok = TRUE)
  if (!is.null(seed)) {
    set.seed(seed)
  }
  n <- nrow(.data)
  first <- c("Alex", "Sam", "Maria", "Jonas", "Lea", "Noah", "Emma", "Luca",
             "Sofia", "David", "Anna", "Ben", "Mia", "Leon", "Sara", "Tom",
             "Nina", "Elias", "Laura", "Finn")
  last <- c("Smith", "Muller", "Rossi", "Meier", "Brown", "Schmid", "Garcia",
            "Keller", "Weber", "Martin", "Fischer", "Lee", "Huber", "Moreau",
            "Novak", "Kowalski", "Jensen", "Silva", "Bauer", "Wagner")
  fn <- sample(first, n, replace = TRUE)
  ln <- sample(last, n, replace = TRUE)
  new <- list()
  if ("name" %in% fields) {
    new$name <- paste(fn, ln)
  }
  if ("email" %in% fields) {
    style <- sample(1:3, n, replace = TRUE)
    user <- ifelse(style == 1, paste0(tolower(fn), ".", tolower(ln)),
            ifelse(style == 2, paste0(tolower(substr(fn, 1, 1)), tolower(ln)),
                   paste0(tolower(fn), sample(10:99, n, replace = TRUE))))
    new$email <- paste0(user, "@example.com")
  }
  if ("ip" %in% fields) {
    net <- sample(c("192.0.2.", "198.51.100.", "203.0.113."), n, replace = TRUE)
    new$ip_address <- paste0(net, sample(1:254, n, replace = TRUE))
  }
  if ("phone" %in% fields) {
    # 555-0100 to 555-0199 are reserved for fictional use
    new$phone <- sprintf("+1 202-555-01%02d", sample(0:99, n, TRUE))
  }
  new <- as.data.frame(new, stringsAsFactors = FALSE)
  pos <- if ("id" %in% names(.data)) match("id", names(.data)) else 0
  out <- .data
  for (nm in names(new)) out[[nm]] <- new[[nm]]
  others <- setdiff(names(out), names(new))
  .keep_attrs(out[append(others, names(new), after = pos)], .data)
}

# Copy non-structural attributes (e.g., the answer key) from `from` to `to`
.keep_attrs <- function(to, from) {
  for (nm in setdiff(names(attributes(from)),
                     c("names", "row.names", "class", names(attributes(to))))) {
    attr(to, nm) <- attr(from, nm)
  }
  to
}
