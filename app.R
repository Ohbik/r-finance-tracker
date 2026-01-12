library(shiny)
library(shinyjs)
library(DBI)
library(RSQLite)
library(dplyr)
library(lubridate)
library(plotly)
library(showtext)
library(sysfonts)
library(sodium)

font_add_google("Poppins", "poppins")
showtext_auto()


# -------------------------
# SQLite Connection Functions
# -------------------------
create_connection <- function() {
  tryCatch({
    conn <- dbConnect(
      SQLite(),
      "finance_db.sqlite"
    )
    return(conn)
  }, error = function(e) {
    showNotification(paste("Database Error:", e$message), type = "error", duration = 5)
    return(NULL)
  })
}

init_db <- function() {
  conn <- create_connection()
  if (is.null(conn)) return(FALSE)
  on.exit(dbDisconnect(conn))
  
  tryCatch({
    # Enable foreign keys in SQLite
    dbExecute(conn, "PRAGMA foreign_keys = ON")
    
    # Users table
    suppressWarnings(dbExecute(conn, "
      CREATE TABLE IF NOT EXISTS users (
        id INTEGER PRIMARY KEY AUTOINCREMENT,
        username TEXT NOT NULL UNIQUE,
        password_hash TEXT NOT NULL,
        created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP
      )
    "))
    
    # Transactions table
    suppressWarnings(dbExecute(conn, "
      CREATE TABLE IF NOT EXISTS transactions (
        id INTEGER PRIMARY KEY AUTOINCREMENT,
        user_id INTEGER NOT NULL,
        date DATE NOT NULL,
        type TEXT NOT NULL CHECK(type IN ('Income', 'Expense')),
        category TEXT NOT NULL,
        amount REAL NOT NULL,
        description TEXT,
        payment_method TEXT,
        recurring INTEGER DEFAULT 0,
        tags TEXT,
        created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP,
        FOREIGN KEY (user_id) REFERENCES users(id) ON DELETE CASCADE
      )
    "))
    
    # Budgets table
    suppressWarnings(dbExecute(conn, "
      CREATE TABLE IF NOT EXISTS budgets (
        id INTEGER PRIMARY KEY AUTOINCREMENT,
        user_id INTEGER NOT NULL,
        category TEXT NOT NULL,
        monthly_limit REAL NOT NULL,
        alert_threshold INTEGER DEFAULT 80,
        created_at TIMESTAMP DEFAULT CURRENT_TIMESTAMP,
        UNIQUE(user_id, category),
        FOREIGN KEY (user_id) REFERENCES users(id) ON DELETE CASCADE
      )
    "))
    
    TRUE
  }, error = function(e) {
    showNotification(paste("DB Init Error:", e$message), type = "error", duration = 5)
    FALSE
  })
}

# -------------------------
# Database CRUD Functions
# -------------------------
load_transactions <- function(user_id, filter = NULL, month = NULL, year = NULL) {
  conn <- create_connection()
  if (is.null(conn)) return(data.frame())
  on.exit(dbDisconnect(conn))
  
  q <- paste0("SELECT * FROM transactions WHERE user_id = ", as.integer(user_id))
  
  if (!is.null(month) && !is.null(year)) {
    q <- paste0(q, " AND strftime('%m', date) = ", sprintf('%02d', month), " AND strftime('%Y', date) = ", year)
  }
  
  if (!is.null(filter) && trimws(filter) != "") {
    f <- paste0("%", gsub("%", "\\%", filter, fixed = TRUE), "%")
    f_quoted <- dbQuoteString(conn, f)
    q <- paste0(q, " AND (description LIKE ", f_quoted, " OR category LIKE ", f_quoted, " OR tags LIKE ", f_quoted, ")")
  }
  
  q <- paste0(q, " ORDER BY date DESC, created_at DESC")
  
  tryCatch({
    suppressWarnings(dbGetQuery(conn, q))
  }, error = function(e) {
    showNotification(paste("Load Error:", e$message), type = "error")
    data.frame()
  })
}

load_budgets <- function(user_id) {
  conn <- create_connection()
  if (is.null(conn)) return(data.frame())
  on.exit(dbDisconnect(conn))
  
  tryCatch({
    suppressWarnings(dbGetQuery(conn, paste0("SELECT * FROM budgets WHERE user_id = ", as.integer(user_id), " ORDER BY category")))
  }, error = function(e) {
    showNotification(paste("Load Error:", e$message), type = "error")
    data.frame()
  })
}

insert_transaction <- function(user_id, trans) {
  conn <- create_connection()
  if (is.null(conn)) return(FALSE)
  on.exit(dbDisconnect(conn))
  
  q <- paste0(
    "INSERT INTO transactions (user_id, date, type, category, amount, description, payment_method, recurring, tags) VALUES (",
    as.integer(user_id), ",",
    dbQuoteString(conn, trans$date), ",",
    dbQuoteString(conn, trans$type), ",",
    dbQuoteString(conn, trans$category), ",",
    as.numeric(trans$amount), ",",
    dbQuoteString(conn, trans$description), ",",
    dbQuoteString(conn, trans$payment_method), ",",
    ifelse(trans$recurring, 1, 0), ",",
    dbQuoteString(conn, trans$tags), ");"
  )
  
  tryCatch({
    suppressWarnings(dbExecute(conn, q))
    TRUE
  }, error = function(e) {
    showNotification(paste("Insert Error:", e$message), type = "error")
    FALSE
  })
}

update_transaction_db <- function(user_id, id, trans) {
  conn <- create_connection()
  if (is.null(conn)) return(FALSE)
  on.exit(dbDisconnect(conn))
  
  q <- paste0(
    "UPDATE transactions SET ",
    "date = ", dbQuoteString(conn, trans$date), ",",
    "type = ", dbQuoteString(conn, trans$type), ",",
    "category = ", dbQuoteString(conn, trans$category), ",",
    "amount = ", as.numeric(trans$amount), ",",
    "description = ", dbQuoteString(conn, trans$description), ",",
    "payment_method = ", dbQuoteString(conn, trans$payment_method), ",",
    "recurring = ", ifelse(trans$recurring, 1, 0), ",",
    "tags = ", dbQuoteString(conn, trans$tags),
    " WHERE id = ", as.integer(id), " AND user_id = ", as.integer(user_id), ";"
  )
  
  tryCatch({
    suppressWarnings(dbExecute(conn, q))
    TRUE
  }, error = function(e) {
    showNotification(paste("Update Error:", e$message), type = "error")
    FALSE
  })
}

delete_transaction_db <- function(user_id, id) {
  conn <- create_connection()
  if (is.null(conn)) return(FALSE)
  on.exit(dbDisconnect(conn))
  
  tryCatch({
    suppressWarnings(dbExecute(conn, paste0("DELETE FROM transactions WHERE id = ", as.integer(id), " AND user_id = ", as.integer(user_id))))
    TRUE
  }, error = function(e) {
    showNotification(paste("Delete Error:", e$message), type = "error")
    FALSE
  })
}

insert_budget <- function(user_id, budget) {
  conn <- create_connection()
  if (is.null(conn)) return(FALSE)
  on.exit(dbDisconnect(conn))
  
  q <- paste0(
    "INSERT OR REPLACE INTO budgets (user_id, category, monthly_limit, alert_threshold) VALUES (",
    as.integer(user_id), ",",
    dbQuoteString(conn, budget$category), ",",
    as.numeric(budget$monthly_limit), ",",
    as.integer(budget$alert_threshold), ")"
  )
  tryCatch({
    suppressWarnings(dbExecute(conn, q))
    TRUE
  }, error = function(e) {
    showNotification(paste("Budget Error:", e$message), type = "error")
    FALSE
  })
}

delete_budget_db <- function(user_id, id) {
  conn <- create_connection()
  if (is.null(conn)) return(FALSE)
  on.exit(dbDisconnect(conn))
  
  tryCatch({
    suppressWarnings(dbExecute(conn, paste0("DELETE FROM budgets WHERE id = ", as.integer(id), " AND user_id = ", as.integer(user_id))))
    TRUE
  }, error = function(e) {
    showNotification(paste("Delete Error:", e$message), type = "error")
    FALSE
  })
}

get_month_stats <- function(user_id) {
  conn <- create_connection()
  if (is.null(conn)) return(list(income = 0, expense = 0, balance = 0))
  on.exit(dbDisconnect(conn))
  
  tryCatch({
    q <- paste0(
      "SELECT ",
      "SUM(CASE WHEN type = 'Income' THEN amount ELSE 0 END) as income, ",
      "SUM(CASE WHEN type = 'Expense' THEN amount ELSE 0 END) as expense ",
      "FROM transactions ",
      "WHERE user_id = ", as.integer(user_id),
      " AND strftime('%Y-%m', date) = strftime('%Y-%m', date('now'))"
    )
    stats <- suppressWarnings(dbGetQuery(conn, q))
    
    income <- ifelse(is.na(stats$income[1]), 0, stats$income[1])
    expense <- ifelse(is.na(stats$expense[1]), 0, stats$expense[1])
    
    list(income = income, expense = expense, balance = income - expense)
  }, error = function(e) {
    list(income = 0, expense = 0, balance = 0)
  })
}

get_budget_status <- function(user_id) {
  conn <- create_connection()
  if (is.null(conn)) return(data.frame())
  on.exit(dbDisconnect(conn))
  
  tryCatch({
    budgets <- suppressWarnings(dbGetQuery(conn, paste0("SELECT * FROM budgets WHERE user_id = ", as.integer(user_id))))
    if (nrow(budgets) == 0) return(data.frame())
    
    q_spending <- paste0(
      "SELECT category, SUM(amount) as spent FROM transactions ",
      "WHERE user_id = ", as.integer(user_id), " AND type = 'Expense'",
      " AND strftime('%Y-%m', date) = strftime('%Y-%m', date('now')) ",
      "GROUP BY category"
    )
    spending <- suppressWarnings(dbGetQuery(conn, q_spending))
    
    budgets$spent <- 0
    for (i in seq_len(nrow(budgets))) {
      spent_row <- spending[spending$category == budgets$category[i], ]
      if (nrow(spent_row) > 0) {
        budgets$spent[i] <- spent_row$spent[1]
      }
    }
    
    budgets$percentage <- round((budgets$spent / budgets$monthly_limit) * 100, 1)
    budgets$status <- ifelse(budgets$percentage >= 100, "Over", 
                             ifelse(budgets$percentage >= budgets$alert_threshold, "Warning", "Good"))
    
    budgets
  }, error = function(e) {
    data.frame()
  })
}

handle_recurring_transactions <- function(user_id) {
  conn <- create_connection()
  if (is.null(conn)) return()
  on.exit(dbDisconnect(conn))
  
  tryCatch({
    # Get the LATEST transaction for each recurring series for efficiency
    latest_recurring_trans <- dbGetQuery(conn, paste0(
      "SELECT t1.* FROM transactions t1 ",
      "INNER JOIN (",
      "  SELECT MAX(id) as max_id FROM transactions ",
      "  WHERE user_id = ", as.integer(user_id), " AND recurring = TRUE ",
      "  GROUP BY type, category, amount, description, payment_method, recurring, tags",
      ") t2 ON t1.id = t2.max_id"
    ))
    
    if (nrow(latest_recurring_trans) > 0) {
      for (i in 1:nrow(latest_recurring_trans)) {
        trans <- latest_recurring_trans[i, ]
        last_date <- as.Date(trans$date)
        next_date <- last_date %m+% months(1)
        
        # Loop to create all missing transactions up to the current date
        while (next_date <= Sys.Date()) {
          new_trans <- trans
          new_trans$date <- as.character(next_date)
          
          # Insert the new transaction, which will also be marked as recurring
          insert_transaction(user_id, new_trans)
          
          # Move to the next month for the next iteration
          next_date <- next_date %m+% months(1)
        }
      }
    }
  }, error = function(e) {
    showNotification(paste("Recurring Error:", e$message), type = "error")
  })
}

# -------------------------
# UI
# -------------------------
login_ui <- div(
  id = "login_page",
  style = "height: 100vh; display: flex; align-items: center; justify-content: center; background: linear-gradient(135deg, #0a0e1a 0%, #1a1f35 100%);",
  div(
    class = "login-box",
    uiOutput("login_form_ui")
  )
)

ui <- fluidPage(
  useShinyjs(),
  
  tags$head(
    tags$link(href = "https://fonts.googleapis.com/css2?family=Poppins:wght@300;400;500;600;700&display=swap", rel = "stylesheet"),
    tags$style(HTML("
      .login-box {
        background: rgba(20, 27, 45, 0.85);
        padding: 40px;
        border-radius: 20px;
        box-shadow: 0 10px 40px rgba(0,0,0,0.5);
        width: 400px;
        backdrop-filter: blur(10px);
        border: 1px solid rgba(255,255,255,0.1);
      }
      .login-title {
        color: #10b981;
        font-size: 24px;
        font-weight: 700;
        text-align: center;
        margin-bottom: 30px;
      }
      .login-input {
        width: 100%;
        margin-bottom: 20px;
      }
      .login-btn {
        width: 100%;
        padding: 15px;
        font-size: 16px;
      }
      .switch-link {
        color: #10b981;
        cursor: pointer;
        text-align: center;
        display: block;
        margin-top: 20px;
        font-size: 14px;
      }
      .switch-link:hover {
        text-decoration: underline;
      }

      * {
        font-family: 'Poppins', sans-serif;
        margin: 0;
        padding: 0;
        box-sizing: border-box;
      }
      
      body {
        background: linear-gradient(135deg, #0a0e1a 0%, #1a1f35 100%);
        color: #f1f5f9;
        min-height: 100vh;
      }
      
      .main-container {
        max-width: 1600px;
        margin: 0 auto;
        padding: 20px;
      }
      
      .header-section {
        background: linear-gradient(135deg, #141b2d 0%, #1e2739 100%);
        border-radius: 20px;
        padding: 30px 40px;
        margin-bottom: 30px;
        box-shadow: 0 10px 40px rgba(0, 0, 0, 0.3);
      }
      
      .header-title {
        display: flex;
        align-items: center;
        gap: 15px;
        margin-bottom: 10px;
      }
      
      .header-title h1 {
        font-size: 32px;
        font-weight: 700;
        background: linear-gradient(135deg, #10b981 0%, #06b6d4 100%);
        -webkit-background-clip: text;
        -webkit-text-fill-color: transparent;
        margin: 0;
      }
      
      .header-subtitle {
        color: #94a3b8;
        font-size: 14px;
        margin-bottom: 25px;
      }
      
      .stats-container {
        display: grid;
        grid-template-columns: repeat(3, 1fr);
        gap: 20px;
        margin-top: 25px;
      }
      
      .stat-card {
        background: rgba(30, 39, 57, 0.6);
        border-radius: 15px;
        padding: 25px;
        text-align: center;
        backdrop-filter: blur(10px);
        border: 1px solid rgba(255, 255, 255, 0.05);
        transition: transform 0.3s ease, box-shadow 0.3s ease;
      }
      
      .stat-card:hover {
        transform: translateY(-5px);
        box-shadow: 0 15px 40px rgba(0, 0, 0, 0.4);
      }
      
      .stat-value {
        font-size: 32px;
        font-weight: 700;
        margin-bottom: 8px;
      }
      
      .stat-label {
        color: #94a3b8;
        font-size: 13px;
        font-weight: 500;
        text-transform: uppercase;
        letter-spacing: 1px;
      }
      
      .income-color { color: #22c55e; }
      .expense-color { color: #ef4444; }
      .balance-color { color: #10b981; }
      
      .nav-section {
        background: rgba(20, 27, 45, 0.8);
        border-radius: 15px;
        padding: 15px 30px;
        margin-bottom: 25px;
        display: flex;
        gap: 15px;
        backdrop-filter: blur(10px);
      }
      
      .nav-btn {
        background: rgba(30, 39, 57, 0.6);
        border: 2px solid transparent;
        border-radius: 12px;
        padding: 12px 28px;
        color: #f1f5f9;
        font-weight: 600;
        font-size: 14px;
        cursor: pointer;
        transition: all 0.3s ease;
      }
      
      .nav-btn:hover {
        background: rgba(16, 185, 129, 0.2);
        border-color: #10b981;
        transform: translateY(-2px);
      }
      
      .nav-btn.active {
        background: linear-gradient(135deg, #10b981 0%, #059669 100%);
        border-color: #10b981;
        box-shadow: 0 5px 20px rgba(16, 185, 129, 0.4);
      }
      
      .content-section {
        display: grid;
        grid-template-columns: 500px 1fr;
        gap: 25px;
      }
      
      .form-panel, .list-panel {
        background: rgba(20, 27, 45, 0.8);
        border-radius: 20px;
        padding: 30px;
        backdrop-filter: blur(10px);
        border: 1px solid rgba(255, 255, 255, 0.05);
        box-shadow: 0 10px 40px rgba(0, 0, 0, 0.3);
      }
      
      .panel-header {
        font-size: 20px;
        font-weight: 700;
        margin-bottom: 25px;
        padding-bottom: 15px;
        border-bottom: 2px solid rgba(255, 255, 255, 0.1);
        color: #10b981;
      }
      
      .form-group {
        margin-bottom: 20px;
      }
      
      .form-group label {
        display: block;
        color: #94a3b8;
        font-size: 13px;
        font-weight: 600;
        margin-bottom: 8px;
        text-transform: uppercase;
        letter-spacing: 0.5px;
      }
      
      .form-control, .selectize-input {
        background: rgba(30, 39, 57, 0.6) !important;
        border: 2px solid rgba(255, 255, 255, 0.1) !important;
        border-radius: 10px !important;
        color: #f1f5f9 !important;
        padding: 12px 15px !important;
        font-size: 14px !important;
        transition: all 0.3s ease !important;
        width: 100%;
      }
      
      .form-control:focus, .selectize-input.focus {
        background: rgba(30, 39, 57, 0.8) !important;
        border-color: #10b981 !important;
        outline: none !important;
        box-shadow: 0 0 0 3px rgba(16, 185, 129, 0.1) !important;
      }
      
      textarea.form-control {
        resize: vertical;
        min-height: 80px;
      }
      
      .checkbox-wrapper {
        display: flex;
        align-items: center;
        gap: 10px;
        margin: 15px 0;
      }
      
      .checkbox-wrapper input[type='checkbox'] {
        width: 20px;
        height: 20px;
        cursor: pointer;
      }
      
      .checkbox-wrapper label {
        margin: 0;
        cursor: pointer;
        color: #94a3b8;
        font-size: 14px;
      }
      
      .btn-container {
        display: flex;
        gap: 12px;
        margin-top: 25px;
      }
      
      .btn {
        flex: 1;
        padding: 14px 25px;
        border: none;
        border-radius: 12px;
        font-weight: 600;
        font-size: 14px;
        cursor: pointer;
        transition: all 0.3s ease;
        text-transform: uppercase;
        letter-spacing: 0.5px;
      }
      
      .btn-primary {
        background: linear-gradient(135deg, #10b981 0%, #059669 100%);
        color: white;
        box-shadow: 0 5px 20px rgba(16, 185, 129, 0.3);
      }
      
      .btn-primary:hover {
        transform: translateY(-2px);
        box-shadow: 0 8px 25px rgba(16, 185, 129, 0.4);
      }
      
      .btn-secondary {
        background: rgba(30, 39, 57, 0.8);
        color: #f1f5f9;
        border: 2px solid rgba(255, 255, 255, 0.1);
      }
      
      .btn-secondary:hover {
        background: rgba(30, 39, 57, 1);
        border-color: rgba(255, 255, 255, 0.2);
      }
      
      .btn-danger {
        background: linear-gradient(135deg, #ef4444 0%, #dc2626 100%);
        color: white;
        box-shadow: 0 5px 20px rgba(239, 68, 68, 0.3);
      }
      
      .btn-danger:hover {
        transform: translateY(-2px);
        box-shadow: 0 8px 25px rgba(239, 68, 68, 0.4);
      }
      
      .btn-info {
        background: linear-gradient(135deg, #06b6d4 0%, #0891b2 100%);
        color: white;
        box-shadow: 0 5px 20px rgba(6, 182, 212, 0.3);
      }
      
      .search-box {
        margin-bottom: 20px;
      }
      
      .search-box input {
        width: 100%;
        background: rgba(30, 39, 57, 0.6);
        border: 2px solid rgba(255, 255, 255, 0.1);
        border-radius: 10px;
        padding: 12px 15px 12px 40px;
        color: #f1f5f9;
        font-size: 14px;
      }
      
      .search-box::before {
        content: '🔍';
        position: absolute;
        left: 15px;
        top: 50%;
        transform: translateY(-50%);
        font-size: 16px;
      }
      
      .table-responsive {
        max-height: 600px;
        overflow-y: auto;
        border-radius: 12px;
      }
      
      .table {
        width: 100%;
        border-collapse: separate;
        border-spacing: 0;
      }
      
      .table thead th {
        background: rgba(16, 185, 129, 0.1);
        color: #10b981;
        padding: 15px;
        text-align: left;
        font-weight: 600;
        font-size: 13px;
        text-transform: uppercase;
        letter-spacing: 1px;
        position: sticky;
        top: 0;
        z-index: 10;
      }
      
      .table tbody tr {
        background: rgba(30, 39, 57, 0.4);
        border-bottom: 1px solid rgba(255, 255, 255, 0.05);
        transition: all 0.3s ease;
        cursor: pointer;
      }
      
      .table tbody tr:hover {
        background: rgba(30, 39, 57, 0.8);
        transform: scale(1.01);
      }
      
      .table tbody td {
        padding: 15px;
        color: #f1f5f9;
        font-size: 14px;
      }
      
      .badge {
        display: inline-block;
        padding: 5px 12px;
        border-radius: 8px;
        font-size: 12px;
        font-weight: 600;
      }
      
      .badge-income {
        background: rgba(34, 197, 94, 0.2);
        color: #22c55e;
      }
      
      .badge-expense {
        background: rgba(239, 68, 68, 0.2);
        color: #ef4444;
      }
      
      .badge-good {
        background: rgba(34, 197, 94, 0.2);
        color: #22c55e;
      }
      
      .badge-warning {
        background: rgba(245, 158, 11, 0.2);
        color: #f59e0b;
      }
      
      .badge-over {
        background: rgba(239, 68, 68, 0.2);
        color: #ef4444;
      }
      
      .action-buttons {
        display: flex;
        gap: 8px;
        margin-top: 15px;
      }
      
      .selectize-dropdown {
        background: rgba(20, 27, 45, 0.95) !important;
        border: 2px solid rgba(16, 185, 129, 0.3) !important;
        border-radius: 10px !important;
        color: #f1f5f9 !important;
      }
      
      .selectize-dropdown-content {
        max-height: 200px;
      }
      
      .selectize-dropdown .option {
        padding: 10px 15px !important;
        color: #f1f5f9 !important;
      }
      
      .selectize-dropdown .option:hover,
      .selectize-dropdown .active {
        background: rgba(16, 185, 129, 0.2) !important;
        color: #10b981 !important;
      }
      
      ::-webkit-scrollbar {
        width: 10px;
        height: 10px;
      }
      
      ::-webkit-scrollbar-track {
        background: rgba(30, 39, 57, 0.4);
        border-radius: 5px;
      }
      
      ::-webkit-scrollbar-thumb {
        background: rgba(16, 185, 129, 0.5);
        border-radius: 5px;
      }
      
      ::-webkit-scrollbar-thumb:hover {
        background: rgba(16, 185, 129, 0.7);
      }
      
      .shiny-notification {
        background: rgba(20, 27, 45, 0.95);
        color: #f1f5f9;
        border: 2px solid #10b981;
        border-radius: 12px;
        box-shadow: 0 10px 40px rgba(0, 0, 0, 0.5);
        font-family: 'Poppins', sans-serif;
      }
      
      .progress-bar {
        height: 8px;
        background: rgba(16, 185, 129, 0.2);
        border-radius: 4px;
        overflow: hidden;
        margin-top: 8px;
      }
      
      .progress-fill {
        height: 100%;
        background: linear-gradient(90deg, #10b981, #06b6d4);
        border-radius: 4px;
        transition: width 0.3s ease;
      }
      .graph-insights-section {
  display: grid;
  grid-template-columns: 1fr 1fr;
  gap: 20px;
  margin-bottom: 25px;
}

.graph-card {
  background: rgba(20, 27, 45, 0.8);
  border-radius: 20px;
  padding: 30px;
  backdrop-filter: blur(10px);
  border: 1px solid rgba(255, 255, 255, 0.05);
  box-shadow: 0 10px 40px rgba(0, 0, 0, 0.3);
}

.graph-card h3 {
  color: #10b981;
  font-size: 18px;
  font-weight: 600;
  margin-bottom: 20px;
}

.budget-progress-card {
  margin-bottom: 15px;
}

.progress-bar-container {
  background-color: #334155;
  border-radius: 10px;
  height: 20px;
  width: 100%;
  margin: 5px 0;
}

.progress-bar {
  height: 100%;
  background-color: #38bdf8;
  border-radius: 10px;
}

.modal-content {
  background: rgba(20, 27, 45, 0.95) !important;
  color: #f1f5f9 !important;
  border: 2px solid #10b981 !important;
  border-radius: 12px !important;
  box-shadow: 0 10px 40px rgba(0, 0, 0, 0.5) !important;
}

.modal-header {
  border-bottom: 1px solid rgba(255, 255, 255, 0.1) !important;
}

.modal-title {
  color: #10b981 !important;
  font-weight: 700;
}

.modal-body {
  color: #f1f5f9 !important;
}

.modal-footer {
  border-top: 1px solid rgba(255, 255, 255, 0.1) !important;
}

.close {
  color: #f1f5f9 !important;
  opacity: 0.8 !important;
}

.close:hover {
  color: #10b981 !important;
  opacity: 1 !important;
}

    "))
  ),
  
  login_ui,
  
  shinyjs::hidden(
    div(id = "main_app",
        class = "main-container",
        
        # -------------------------
        # Header Section
        # -------------------------
        div(class = "header-section",
            div(style="display: flex; justify-content: space-between; align-items: center;",
                div(class = "header-title",
                    tags$span(style = "font-size: 36px;", "💰"),
                    tags$h1("Finance Tracker Pro")
                ),
                div(style="text-align: right;",
                    uiOutput("user_info"),
                    actionButton("logout_btn", "Logout", class = "btn btn-danger", style="padding: 8px 16px; font-size: 12px;")
                )
            ),
            div(class = "header-subtitle",
                "Track expenses, manage budgets, achieve financial goals with intelligent insights"
            ),
            div(class = "stats-container",
                div(class = "stat-card",
                    div(class = "stat-value income-color", textOutput("stat_income", inline = TRUE)),
                    div(class = "stat-label", "Monthly Income")
                ),
                div(class = "stat-card",
                    div(class = "stat-value expense-color", textOutput("stat_expense", inline = TRUE)),
                    div(class = "stat-label", "Monthly Expenses")
                ),
                div(class = "stat-card",
                    div(class = "stat-value balance-color", textOutput("stat_balance", inline = TRUE)),
                    div(class = "stat-label", "Net Balance")
                )
            )
        ),
        
        # -------------------------
        # Graph & Insights Panel (Below Header)
        # -------------------------
        div(class = "graph-insights-section",
            # Monthly Income vs Expenses
            div(class = "graph-card",
                tags$h3("📊 Monthly Income vs Expenses"),
                plotlyOutput("monthly_bar_chart", height = "300px")
            ),
            # Category-wise Expenses Pie Chart
            div(class = "graph-card",
                tags$h3("🍰 Expenses by Category"),
                plotlyOutput("category_pie_chart", height = "300px")
            )
        ),
        # -------------------------
        # Navigation Section
        # -------------------------
        div(class = "nav-section",
            actionButton("nav_transactions", "💳 Transactions", class = "nav-btn active"),
            actionButton("nav_budgets", "📊 Budgets", class = "nav-btn"),
            actionButton("nav_report", "📈 Generate Report", class = "nav-btn")
        ),
        
        # -------------------------
        # Content Section
        # -------------------------
        div(class = "content-section",
            
            # Form Panel
            div(class = "form-panel",
                uiOutput("form_content")
            ),
            
            # List Panel
            div(class = "list-panel",
                div(class = "panel-header", "📋 Records"),
                div(class = "search-box", style = "position: relative;",
                    textInput("search_query", NULL, placeholder = "      Search transactions...", width = "100%")
                ),
                uiOutput("list_content")
            )
        )
    )))

# -------------------------
# Server
# -------------------------
server <- function(input, output, session) {
  
  # Initialize database
  init_db()
  
  # --- User Authentication ---
  auth_rv <- reactiveValues(
    user_id = NULL,
    is_logged_in = FALSE,
    show_signup = FALSE 
  )
  
  # Render login/signup UI
  output$login_form_ui <- renderUI({
    if (auth_rv$show_signup) {
      signup_form()
    } else {
      login_form()
    }
  })
  
  login_form <- function() {
    tagList(
      div(class = "login-title", "Login"),
      textInput("login_user", NULL, placeholder = "Username", width = "100%"),
      passwordInput("login_pass", NULL, placeholder = "Password", width = "100%"),
      actionButton("login_btn", "Login", class = "btn btn-primary login-btn"),
      div(class = "switch-link", onclick = "Shiny.setInputValue('switch_to_signup', Math.random())", "Don't have an account? Sign Up")
    )
  }
  
  signup_form <- function() {
    tagList(
      div(class = "login-title", "Sign Up"),
      textInput("signup_user", NULL, placeholder = "Choose a username", width = "100%"),
      passwordInput("signup_pass", NULL, placeholder = "Choose a password", width = "100%"),
      passwordInput("signup_pass_confirm", NULL, placeholder = "Confirm password", width = "100%"),
      actionButton("signup_btn", "Sign Up", class = "btn btn-primary login-btn"),
      div(class = "switch-link", onclick = "Shiny.setInputValue('switch_to_login', Math.random())", "Already have an account? Login")
    )
  }
  
  # Switch between login and signup
  observeEvent(input$switch_to_signup, {
    auth_rv$show_signup <- TRUE
  })
  
  observeEvent(input$switch_to_login, {
    auth_rv$show_signup <- FALSE
  })
  
  # --- Sign Up Logic ---
  observeEvent(input$signup_btn, {
    user <- trimws(input$signup_user)
    pass <- input$signup_pass
    pass_confirm <- input$signup_pass_confirm
    
    # Validations
    if (user == "" || pass == "") {
      showNotification("Username and password cannot be empty.", type = "warning")
      return()
    }
    if (pass != pass_confirm) {
      showNotification("Passwords do not match.", type = "warning")
      return()
    }
    
    conn <- create_connection()
    if (is.null(conn)) return()
    on.exit(dbDisconnect(conn))
    
    # Check if user exists
    user_exists <- suppressWarnings(dbGetQuery(conn, paste0("SELECT COUNT(*) FROM users WHERE username = ", dbQuoteString(conn, user))))[[1]] > 0
    if (user_exists) {
      showNotification("Username already taken. Please choose another.", type = "warning")
      return()
    }
    
    # Hash password and insert user
    password_hash <- password_store(pass)
    
    q <- paste0(
      "INSERT INTO users (username, password_hash) VALUES (",
      dbQuoteString(conn, user), ",",
      dbQuoteString(conn, password_hash), ")"
    )
    
    tryCatch({
      suppressWarnings(dbExecute(conn, q))
      showNotification("Account created successfully! Please log in.", type = "message", duration = 5)
      auth_rv$show_signup <- FALSE # Switch to login view
    }, error = function(e) {
      showNotification(paste("Signup Error:", e$message), type = "error")
    })
  })
  
  # --- Login Logic ---
  observeEvent(input$login_btn, {
    user <- trimws(input$login_user)
    pass <- input$login_pass
    
    if (user == "" || pass == "") {
      showNotification("Username and password cannot be empty.", type = "warning")
      return()
    }
    
    conn <- create_connection()
    if (is.null(conn)) return()
    on.exit(dbDisconnect(conn))
    
    user_data <- suppressWarnings(dbGetQuery(conn, paste0("SELECT id, password_hash FROM users WHERE username = ", dbQuoteString(conn, user))))
    
    if (nrow(user_data) == 1 && password_verify(user_data$password_hash[1], pass)) {
      auth_rv$is_logged_in <- TRUE
      auth_rv$user_id <- user_data$id[1]
      
      shinyjs::hide("login_page")
      shinyjs::show("main_app")
      
      # Initial data load for the logged-in user
      rv$refresh <- rv$refresh + 1 
      
      showNotification(paste("Welcome,", user), type = "message", duration = 3)
    } else {
      showNotification("Invalid username or password.", type = "error")
    }
  })
  
  # --- User Info and Logout ---
  output$user_info <- renderUI({
    req(auth_rv$is_logged_in)
    tags$p(style="color: #94a3b8; font-size: 14px; margin-bottom: 8px;", 
           "Logged in as ", tags$b(input$login_user))
  })
  
  observeEvent(input$logout_btn, {
    auth_rv$is_logged_in <- FALSE
    auth_rv$user_id <- NULL
    
    # Reset reactive values
    rv$transactions <- data.frame()
    rv$budgets <- data.frame()
    rv$refresh <- 0
    
    shinyjs::show("login_page")
    shinyjs::hide("main_app")
    
    showNotification("You have been logged out.", type = "message")
  })
  
  # Reactive values
  rv <- reactiveValues(
    current_view = "transactions",
    edit_id = NULL,
    transactions = data.frame(),
    budgets = data.frame(),
    refresh = 0
  )
  
  # Load data
  observe({
    req(auth_rv$is_logged_in)
    rv$refresh
    handle_recurring_transactions(auth_rv$user_id)
    rv$transactions <- load_transactions(auth_rv$user_id, filter = input$search_query)
    rv$budgets <- get_budget_status(auth_rv$user_id)
  })
  
  # Update stats
  output$stat_income <- renderText({
    req(auth_rv$is_logged_in)
    rv$refresh
    stats <- get_month_stats(auth_rv$user_id)
    sprintf("Php %.2f", stats$income)
  })
  
  output$stat_expense <- renderText({
    req(auth_rv$is_logged_in)
    rv$refresh
    stats <- get_month_stats(auth_rv$user_id)
    sprintf("Php %.2f", stats$expense)
  })
  
  output$stat_balance <- renderText({
    req(auth_rv$is_logged_in)
    rv$refresh
    stats <- get_month_stats(auth_rv$user_id)
    sprintf("Php %.2f", stats$balance)
  })
  
  # Navigation
  observeEvent(input$nav_transactions, {
    rv$current_view <- "transactions"
    rv$edit_id <- NULL
    removeClass("nav_transactions", "active")
    removeClass("nav_budgets", "active")
    addClass("nav_transactions", "active")
  })
  
  observeEvent(input$nav_budgets, {
    rv$current_view <- "budgets"
    rv$edit_id <- NULL
    removeClass("nav_transactions", "active")
    removeClass("nav_budgets", "active")
    addClass("nav_budgets", "active")
  })
  
  observeEvent(input$nav_report, {
    req(auth_rv$is_logged_in)
    conn <- create_connection()
    if (!is.null(conn)) {
      on.exit(dbDisconnect(conn))
      
      q_report <- paste0("
        SELECT 
          category,
          SUM(CASE WHEN type = 'Expense' THEN amount ELSE 0 END) as total_expense,
          SUM(CASE WHEN type = 'Income' THEN amount ELSE 0 END) as total_income,
          COUNT(*) as transactions
        FROM transactions
        WHERE user_id = ", as.integer(auth_rv$user_id), " 
              AND strftime('%Y-%m', date) = strftime('%Y-%m', 'now')
        GROUP BY category
        ORDER BY total_expense DESC
      ")
      
      tryCatch({
        report <- dbGetQuery(conn, q_report)
      }, error = function(e) {
        showNotification(paste("Report Error:", e$message), type = "error")
        report <- data.frame()
      })
      
      if (nrow(report) > 0) {
        total_expense <- sum(report$total_expense)
        total_income <- sum(report$total_income)
        balance <- total_income - total_expense
        
        msg <- paste0(
          "📊 MONTHLY FINANCIAL REPORT\n\n",
          sprintf("Total Income: Php %.2f\nTotal Expense: Php %.2f\nBalance: Php %.2f\n\n",
                  total_income, total_expense, balance),
          paste(sprintf("%-20s: Expense: Php %.2f | Income: Php %.2f", 
                        report$category, report$total_expense, report$total_income), 
                collapse = "\n")
        )
        
        showModal(modalDialog(
          title = "Monthly Financial Report",
          tags$pre(
            style = "color: #f1f5f9; background: rgba(30, 39, 57, 0.8); padding: 20px; border-radius: 10px; font-family: 'Poppins', monospace;",
            msg
          ),
          footer = tagList(
            downloadButton("download_report_pdf", "🖨 Download PDF", class = "btn btn-info"),
            modalButton("Close")
          ),
          easyClose = TRUE
        ))
      } else {
        showNotification("No transactions this month", type = "message")
      }
    }
  })
  
  # -------------------------
  # Download PDF
  # -------------------------
  output$download_report_pdf <- downloadHandler(
    filename = function() {
      paste0("Monthly_Financial_Report_", format(Sys.Date(), "%Y_%m"), ".pdf")
    },
    content = function(file) {
      removeModal()
      req(auth_rv$is_logged_in)
      conn <- create_connection()
      on.exit(dbDisconnect(conn))
      
      q_report <- paste0("
        SELECT 
          category,
          SUM(CASE WHEN type = 'Expense' THEN amount ELSE 0 END) as total_expense,
          SUM(CASE WHEN type = 'Income' THEN amount ELSE 0 END) as total_income,
          COUNT(*) as transactions
        FROM transactions
        WHERE user_id = ", as.integer(auth_rv$user_id), "
              AND strftime('%Y-%m', date) = strftime('%Y-%m', 'now')
        GROUP BY category
        ORDER BY total_expense DESC
      ")
      
      tryCatch({
        report <- dbGetQuery(conn, q_report)
      }, error = function(e) {
        showNotification(paste("PDF Report Error:", e$message), type = "error")
        report <- data.frame()
      })
      
      total_expense <- sum(report$total_expense)
      total_income <- sum(report$total_income)
      balance <- total_income - total_expense
      
      pdf(file, width = 8.5, height = 11)
      
      # Dark theme background
      par(bg = "#0f172a", mar = c(2, 2, 6, 2), family = "poppins")
      plot.new()
      
      # Header
      title(
        main = "Monthly Financial Report",
        sub = paste("Generated on", format(Sys.Date(), "%B %d, %Y")),
        col.main = "#e5e7eb",
        col.sub = "#94a3b8",
        cex.main = 1.8,
        cex.sub = 1
      )
      
      # Table header background
      rect(0.03, 0.87, 0.97, 0.82, col = "#1e293b", border = NA)
      headers <- c("Category", "Expense", "Income")
      x <- c(0.05, 0.45, 0.65)
      
      for (i in seq_along(headers)) {
        text(x[i], 0.845, headers[i], col = "#38bdf8", font = 2, adj = 0, cex = 1)
      }
      
      # Rows
      y <- 0.79
      for (i in seq_len(nrow(report))) {
        segments(0.04, y - 0.025, 0.96, y - 0.025, col = "#1e293b")
        text(0.05, y, report$category[i], col = "#e5e7eb", adj = 0)
        text(0.45, y, sprintf("Php %.2f", report$total_expense[i]), col = "#f87171", adj = 0)
        text(0.65, y, sprintf("Php %.2f", report$total_income[i]), col = "#4ade80", adj = 0)
        y <- y - 0.05
      }
      
      # Total row
      segments(0.04, y - 0.025, 0.96, y - 0.025, col = "#38bdf8", lwd = 2)
      text(0.05, y, "TOTAL", col = "#38bdf8", adj = 0, font = 2)
      text(0.45, y, sprintf("Php %.2f", total_expense), col = "#f87171", adj = 0, font = 2)
      text(0.65, y, sprintf("Php %.2f", total_income), col = "#4ade80", adj = 0, font = 2)
      
      # Move balance slightly below
      text(0.85, y - 0.05, sprintf("Balance: Php %.2f", balance), col = "#facc15", adj = 1, font = 2)
      
      
      # Footer
      text(0.5, 0.03, "Finance Tracker", col = "#64748b", cex = 0.8)
      
      dev.off()
    }
  )
  
  # Monthly Income vs Expenses Bar Chart
  output$monthly_bar_chart <- renderPlotly({
    df <- rv$transactions %>%
      mutate(month = format(as.Date(date), "%b %Y")) %>%
      group_by(month, type) %>%
      summarise(total = sum(amount), .groups = "drop")
    
    plot_ly(df, x = ~month, y = ~total, color = ~type, type = 'bar') %>%
      layout(barmode = 'group',
             yaxis = list(title = "Amount (Php)"),
             xaxis = list(title = "Month"))
  })
  
  # Category-wise Expenses Pie Chart
  output$category_pie_chart <- renderPlotly({
    df <- rv$transactions %>%
      filter(type == "Expense") %>%
      group_by(category) %>%
      summarise(total = sum(amount), .groups = "drop")
    
    plot_ly(df, labels = ~category, values = ~total, type = 'pie',
            textinfo = 'label+percent', insidetextorientation = 'radial') %>%
      layout(showlegend = TRUE)
  })
  
  
  # Form content
  output$form_content <- renderUI({
    if (rv$current_view == "transactions") {
      transaction_form()
    } else {
      budget_form()
    }
  })
  
  # Transaction form
  transaction_form <- function() {
    tagList(
      div(class = "panel-header", "💸 Transaction Details"),
      div(class = "form-group",
          tags$label("Date *"),
          dateInput("trans_date", NULL, value = Sys.Date(), width = "100%")
      ),
      div(class = "form-group",
          tags$label("Type *"),
          selectInput("trans_type", NULL, choices = c("Income", "Expense"), width = "100%")
      ),
      div(class = "form-group",
          tags$label("Category *"),
          selectInput("trans_category", NULL, 
                      choices = c("Food", "Transportation", "Housing", "Utilities", 
                                  "Entertainment", "Healthcare", "Shopping", "Education",
                                  "Salary", "Business", "Investment", "Other"),
                      width = "100%")
      ),
      div(class = "form-group",
          tags$label("Amount *"),
          numericInput("trans_amount", NULL, value = 0, min = 0, step = 0.01, width = "100%")
      ),
      div(class = "form-group",
          tags$label("Description"),
          textAreaInput("trans_description", NULL, width = "100%", height = "80px")
      ),
      div(class = "form-group",
          tags$label("Payment Method"),
          selectInput("trans_payment", NULL,
                      choices = c("Cash", "Credit Card", "Debit Card", "Bank Transfer", "E-Wallet", "Other"),
                      width = "100%")
      ),
      div(class = "checkbox-wrapper",
          checkboxInput("trans_recurring", "Recurring Transaction", value = FALSE),
          tags$label("for", "trans_recurring")
      ),
      div(class = "form-group",
          tags$label("Tags"),
          textInput("trans_tags", NULL, placeholder = "e.g., groceries, monthly, essential", width = "100%")
      ),
      div(class = "btn-container",
          actionButton("save_transaction", "💾 Save", class = "btn btn-primary"),
          actionButton("clear_transaction", "🗑 Clear", class = "btn btn-secondary")
      )
    )
  }
  
  # Budget form
  budget_form <- function() {
    tagList(
      div(class = "panel-header", "📊 Budget Settings"),
      div(class = "form-group",
          tags$label("Category *"),
          selectInput("budget_category", NULL,
                      choices = c("Food", "Transportation", "Housing", "Utilities", 
                                  "Entertainment", "Healthcare", "Shopping", "Education"),
                      width = "100%")
      ),
      div(class = "form-group",
          tags$label("Monthly Limit *"),
          numericInput("budget_limit", NULL, value = 500, min = 0, step = 0.01, width = "100%")
      ),
      div(class = "form-group",
          tags$label("Alert Threshold (%) *"),
          numericInput("budget_threshold", NULL, value = 80, min = 0, max = 100, step = 1, width = "100%")
      ),
      tags$p(style = "color: #64748b; font-size: 13px; margin: 20px 0;",
             "💡 Budget alerts will trigger when spending reaches the threshold percentage"
      ),
      div(class = "btn-container",
          actionButton("save_budget", "💾 Save Budget", class = "btn btn-primary"),
          actionButton("clear_budget", "🗑 Clear", class = "btn btn-secondary")
      )
    )
  }
  
  # List content
  output$list_content <- renderUI({
    if (rv$current_view == "transactions") {
      transaction_list()
    } else {
      budget_list()
    }
  })
  
  # Transaction list
  transaction_list <- function() {
    df <- rv$transactions
    
    if (nrow(df) == 0) {
      return(div(style = "text-align: center; padding: 40px; color: #64748b;",
                 tags$p(style = "font-size: 18px; margin-bottom: 10px;", "📭"),
                 tags$p("No transactions found"),
                 tags$p(style = "font-size: 13px;", "Add your first transaction to get started")
      ))
    }
    
    tagList(
      div(class = "table-responsive",
          tags$table(class = "table",
                     tags$thead(
                       tags$tr(
                         tags$th("Date"),
                         tags$th("Type"),
                         tags$th("Category"),
                         tags$th("Amount"),
                         tags$th("Description"),
                         tags$th("Actions")
                       )
                     ),
                     tags$tbody(
                       lapply(seq_len(nrow(df)), function(i) {
                         tags$tr(
                           tags$td(format(as.Date(df$date[i]), "%b %d, %Y")),
                           tags$td(
                             span(class = paste0("badge badge-", tolower(df$type[i])),
                                  ifelse(df$type[i] == "Income", "💰 Income", "💸 Expense"))
                           ),
                           tags$td(df$category[i]),
                           tags$td(style = paste0("font-weight: 600; color: ", 
                                                  ifelse(df$type[i] == "Income", "#22c55e", "#ef4444")),
                                   sprintf("Php %.2f", df$amount[i])),
                           tags$td(style = "max-width: 200px; overflow: hidden; text-overflow: ellipsis; white-space: nowrap;",
                                   ifelse(is.na(df$description[i]) || df$description[i] == "", 
                                          tags$span(style = "color: #64748b; font-style: italic;", "No description"),
                                          df$description[i])),
                           tags$td(
                             div(style = "display: flex; gap: 5px;",
                                 actionButton(paste0("edit_", df$id[i]), "✏️", 
                                              class = "btn btn-secondary",
                                              style = "padding: 6px 12px; font-size: 12px;",
                                              onclick = sprintf("Shiny.setInputValue('edit_transaction', %d, {priority: 'event'})", df$id[i])),
                                 actionButton(paste0("delete_", df$id[i]), "🗑️",
                                              class = "btn btn-danger",
                                              style = "padding: 6px 12px; font-size: 12px;",
                                              onclick = sprintf("Shiny.setInputValue('delete_transaction', %d, {priority: 'event'})", df$id[i]))
                             )
                           )
                         )
                       })
                     )
          )
      )
    )
  }
  
  # Budget list
  budget_list <- function() {
    df <- rv$budgets
    
    if (nrow(df) == 0) {
      return(div(style = "text-align: center; padding: 40px; color: #64748b;",
                 tags$p(style = "font-size: 18px; margin-bottom: 10px;", "📊"),
                 tags$p("No budgets configured"),
                 tags$p(style = "font-size: 13px;", "Set up your first budget to track spending")
      ))
    }
    
    tagList(
      div(class = "table-responsive",
          tags$table(class = "table",
                     tags$thead(
                       tags$tr(
                         tags$th("Category"),
                         tags$th("Budget"),
                         tags$th("Spent"),
                         tags$th("Progress"),
                         tags$th("Status"),
                         tags$th("Actions")
                       )
                     ),
                     tags$tbody(
                       lapply(seq_len(nrow(df)), function(i) {
                         progress_width <- min(df$percentage[i], 100)
                         progress_color <- if(df$status[i] == "Over") "#ef4444" else if(df$status[i] == "Warning") "#f59e0b" else "#22c55e"
                         
                         tags$tr(
                           tags$td(style = "font-weight: 600;", df$category[i]),
                           tags$td(sprintf("Php %.2f", df$monthly_limit[i])),
                           tags$td(style = paste0("color: ", progress_color, "; font-weight: 600;"),
                                   sprintf("Php %.2f", df$spent[i])),
                           tags$td(
                             div(class = "progress-bar",
                                 div(class = "progress-fill",
                                     style = sprintf("width: %s%%; background: %s;", progress_width, progress_color))
                             ),
                             tags$span(style = "font-size: 12px; color: #94a3b8;", 
                                       sprintf("%s%%", df$percentage[i]))
                           ),
                           tags$td(
                             span(class = paste0("badge badge-", tolower(df$status[i])),
                                  ifelse(df$status[i] == "Good", "✅ Good",
                                         ifelse(df$status[i] == "Warning", "⚠️ Warning", "❌ Over")))
                           ),
                           tags$td(
                             actionButton(paste0("delete_budget_", df$id[i]), "🗑️",
                                          class = "btn btn-danger",
                                          style = "padding: 6px 12px; font-size: 12px;",
                                          onclick = sprintf("Shiny.setInputValue('delete_budget', %d, {priority: 'event'})", df$id[i]))
                           )
                         )
                       })
                     )
          )
      )
    )
  }
  
  # Save transaction
  observeEvent(input$save_transaction, {
    req(auth_rv$is_logged_in)
    if (is.na(input$trans_amount) || input$trans_amount <= 0) {
      showNotification("Amount must be greater than 0", type = "warning")
      return()
    }
    
    trans <- list(
      date = as.character(input$trans_date),
      type = input$trans_type,
      category = input$trans_category,
      amount = input$trans_amount,
      description = input$trans_description,
      payment_method = input$trans_payment,
      recurring = input$trans_recurring,
      tags = input$trans_tags
    )
    
    if (is.null(rv$edit_id)) {
      success <- insert_transaction(auth_rv$user_id, trans)
      if (success) {
        showNotification("Transaction added successfully!", type = "message", duration = 3)
        rv$refresh <- rv$refresh + 1
        
        # Clear form
        updateDateInput(session, "trans_date", value = Sys.Date())
        updateSelectInput(session, "trans_type", selected = "Expense")
        updateSelectInput(session, "trans_category", selected = "Food")
        updateNumericInput(session, "trans_amount", value = 0)
        updateTextAreaInput(session, "trans_description", value = "")
        updateSelectInput(session, "trans_payment", selected = "Cash")
        updateCheckboxInput(session, "trans_recurring", value = FALSE)
        updateTextInput(session, "trans_tags", value = "")
      }
    } else {
      success <- update_transaction_db(auth_rv$user_id, rv$edit_id, trans)
      if (success) {
        showNotification("Transaction updated successfully!", type = "message", duration = 3)
        rv$edit_id <- NULL
        rv$refresh <- rv$refresh + 1
      }
    }
  })
  
  # Clear transaction form
  observeEvent(input$clear_transaction, {
    rv$edit_id <- NULL
    updateDateInput(session, "trans_date", value = Sys.Date())
    updateSelectInput(session, "trans_type", selected = "Expense")
    updateSelectInput(session, "trans_category", selected = "Food")
    updateNumericInput(session, "trans_amount", value = 0)
    updateTextAreaInput(session, "trans_description", value = "")
    updateSelectInput(session, "trans_payment", selected = "Cash")
    updateCheckboxInput(session, "trans_recurring", value = FALSE)
    updateTextInput(session, "trans_tags", value = "")
    showNotification("Form cleared", type = "message", duration = 2)
  })
  
  # Save budget
  observeEvent(input$save_budget, {
    req(auth_rv$is_logged_in)
    if (is.na(input$budget_limit) || input$budget_limit <= 0) {
      showNotification("Budget limit must be greater than 0", type = "warning")
      return()
    }
    
    budget <- list(
      category = input$budget_category,
      monthly_limit = input$budget_limit,
      alert_threshold = input$budget_threshold
    )
    
    success <- insert_budget(auth_rv$user_id, budget)
    if (success) {
      showNotification("Budget saved successfully!", type = "message", duration = 3)
      rv$refresh <- rv$refresh + 1
      
      # Clear form
      updateSelectInput(session, "budget_category", selected = "Food")
      updateNumericInput(session, "budget_limit", value = 500)
      updateNumericInput(session, "budget_threshold", value = 80)
    }
  })
  
  # Clear budget form
  observeEvent(input$clear_budget, {
    updateSelectInput(session, "budget_category", selected = "Food")
    updateNumericInput(session, "budget_limit", value = 500)
    updateNumericInput(session, "budget_threshold", value = 80)
    showNotification("Form cleared", type = "message", duration = 2)
  })
  
  # Edit transaction
  observeEvent(input$edit_transaction, {
    id <- input$edit_transaction
    df <- rv$transactions
    row <- df[df$id == id, ]
    
    if (nrow(row) > 0) {
      rv$edit_id <- id
      updateDateInput(session, "trans_date", value = as.Date(row$date[1]))
      updateSelectInput(session, "trans_type", selected = row$type[1])
      updateSelectInput(session, "trans_category", selected = row$category[1])
      updateNumericInput(session, "trans_amount", value = row$amount[1])
      updateTextAreaInput(session, "trans_description", 
                          value = ifelse(is.na(row$description[1]), "", row$description[1]))
      updateSelectInput(session, "trans_payment", 
                        selected = ifelse(is.na(row$payment_method[1]), "Cash", row$payment_method[1]))
      updateCheckboxInput(session, "trans_recurring", value = as.logical(row$recurring[1]))
      updateTextInput(session, "trans_tags", 
                      value = ifelse(is.na(row$tags[1]), "", row$tags[1]))
      showNotification(paste("Editing transaction ID:", id), type = "message", duration = 2)
    }
  })
  
  # Delete transaction
  observeEvent(input$delete_transaction, {
    id <- input$delete_transaction
    showModal(modalDialog(
      title = "Confirm Delete",
      "Are you sure you want to delete this transaction?",
      footer = tagList(
        modalButton("Cancel"),
        actionButton("confirm_delete_trans", "Delete", class = "btn btn-danger")
      )
    ))
    rv$delete_trans_id <- id
  })
  
  observeEvent(input$confirm_delete_trans, {
    req(auth_rv$is_logged_in)
    success <- delete_transaction_db(auth_rv$user_id, rv$delete_trans_id)
    if (success) {
      showNotification("Transaction deleted successfully!", type = "message", duration = 3)
      rv$edit_id <- NULL
      rv$refresh <- rv$refresh + 1
      removeModal()
    }
  })
  
  # Delete budget
  observeEvent(input$delete_budget, {
    id <- input$delete_budget
    showModal(modalDialog(
      title = "Confirm Delete",
      "Are you sure you want to delete this budget?",
      footer = tagList(
        modalButton("Cancel"),
        actionButton("confirm_delete_budget", "Delete", class = "btn btn-danger")
      )
    ))
    rv$delete_budget_id <- id
  })
  
  observeEvent(input$confirm_delete_budget, {
    req(auth_rv$is_logged_in)
    success <- delete_budget_db(auth_rv$user_id, rv$delete_budget_id)
    if (success) {
      showNotification("Budget deleted successfully!", type = "message", duration = 3)
      rv$refresh <- rv$refresh + 1
      removeModal()
    }
  })
  
  # Search functionality
  observeEvent(input$search_query, {
    req(auth_rv$is_logged_in)
    rv$transactions <- load_transactions(auth_rv$user_id, filter = input$search_query)
  }, ignoreInit = TRUE)
}

# Run the app
shinyApp(ui = ui, server = server)