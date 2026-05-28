# ==============================================================================
# user_ops.R - User authentication and management
# ==============================================================================

#' Authenticate a user against the database
user_login <- function(conn, username, password) {
  if (!db_is_valid(conn)) {
    return(list(success = FALSE, message = "Database not connected"))
  }
  pw_hash <- hash_password(password)
  db_error <- NULL
  result <- tryCatch({
    db_query(conn,
      "SELECT id, username, role FROM users WHERE username = $1 AND password_hash = $2 AND is_active = TRUE",
      list(username, pw_hash))
  }, error = function(e) {
    db_error <<- e$message
    message(sprintf("[AUTH] DB query failed: %s", e$message))
    data.frame()
  })
  # If the query failed due to missing tables, warn the user
  if (!is.null(db_error)) {
    return(list(success = FALSE,
                message = "Database tables not found. Run sql/init.sql first."))
  }
  if (nrow(result) == 1) {
    # Update last_login
    db_execute(conn, "UPDATE users SET last_login = CURRENT_TIMESTAMP WHERE id = $1",
               list(result$id[1]))
    message(sprintf("[AUTH] User '%s' logged in successfully (role: %s)",
                    result$username[1], result$role[1]))
    list(success = TRUE, user = list(
      id = result$id[1],
      username = result$username[1],
      role = result$role[1]
    ))
  } else {
    message(sprintf("[AUTH] Failed login attempt for '%s'", username))
    list(success = FALSE, message = "Invalid username or password")
  }
}

#' Register a new user
user_register <- function(conn, username, password, email = "", role = "user") {
  if (!db_is_valid(conn)) {
    return(list(success = FALSE, message = "Database not connected"))
  }
  # Check if username exists
  existing <- db_query(conn, "SELECT id FROM users WHERE username = $1", list(username))
  if (nrow(existing) > 0) {
    return(list(success = FALSE, message = "Username already exists"))
  }
  pw_hash <- hash_password(password)
  tryCatch({
    db_execute(conn,
      "INSERT INTO users (username, password_hash, email, role) VALUES ($1, $2, $3, $4)",
      list(username, pw_hash, email, role))
    message(sprintf("[AUTH] Registered new user '%s' (role: %s)", username, role))
    list(success = TRUE, message = "User registered successfully")
  }, error = function(e) {
    list(success = FALSE, message = sprintf("Registration failed: %s", e$message))
  })
}

#' Get user by ID
user_get_by_id <- function(conn, user_id) {
  result <- db_query(conn, "SELECT id, username, email, role, created_at FROM users WHERE id = $1",
                     list(user_id))
  if (nrow(result) == 1) {
    as.list(result[1, ])
  } else {
    NULL
  }
}

#' List all users (admin only)
user_list_all <- function(conn) {
  db_query(conn, "SELECT id, username, email, role, is_active, created_at, last_login FROM users ORDER BY id")
}
