# ==============================================================================
# login_modal.R - User Login / Registration UI components
# ==============================================================================

#' Show the login modal dialog
show_login_modal <- function() {
  shiny::showModal(
    shiny::modalDialog(
      title = "StatsGIS Login",
      size = "s",
      easyClose = FALSE,
      footer = NULL,
      shiny::div(
        style = "padding: 15px;",
        shiny::textInput("login_username", "Username",
                         placeholder = "Enter your username",
                         width = "100%"),
        shiny::passwordInput("login_password", "Password",
                             placeholder = "Enter your password",
                             width = "100%"),
        shiny::br(),
        shiny::actionButton("login_btn", "Login",
                            class = "btn-primary",
                            style = "width: 100%;"),
        shiny::br(), shiny::br(),
        shiny::div(
          style = "text-align: center;",
          shiny::actionLink("show_register", "Register new account")
        ),
        shiny::br(),
        shiny::uiOutput("login_message")
      )
    )
  )
}

#' Show the registration modal dialog
show_register_modal <- function() {
  shiny::showModal(
    shiny::modalDialog(
      title = "Register New Account",
      size = "s",
      easyClose = FALSE,
      footer = NULL,
      shiny::div(
        style = "padding: 15px;",
        shiny::textInput("reg_username", "Username",
                         placeholder = "Choose a username",
                         width = "100%"),
        shiny::passwordInput("reg_password", "Password",
                             placeholder = "Choose a password",
                             width = "100%"),
        shiny::passwordInput("reg_confirm", "Confirm Password",
                             placeholder = "Re-enter password",
                             width = "100%"),
        shiny::textInput("reg_email", "Email (optional)",
                         placeholder = "your@email.com",
                         width = "100%"),
        shiny::br(),
        shiny::actionButton("register_btn", "Register",
                            class = "btn-primary",
                            style = "width: 100%;"),
        shiny::br(), shiny::br(),
        shiny::div(
          style = "text-align: center;",
          shiny::actionLink("back_to_login", "Back to login")
        ),
        shiny::br(),
        shiny::uiOutput("register_message")
      )
    )
  )
}
