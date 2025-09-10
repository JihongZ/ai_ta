# Use R function to call OpenAI API
# Provide context (ESRM64103: syllabus, lectures)
# Design protocol

# Step 1: Set Up Your Environment -----------------------------------------

# Load libraries
library(httr)
library(jsonlite)
library(stringr)
library(glue)
library(markdown)
library(yaml)
library(httr)


# Step 2: Create a Directory Structure ------------------------------------

# dir.create("course_materials", showWarnings = FALSE)
# dir.create("logs", showWarnings = FALSE)


# Step 3: Process Course Materials ----------------------------------------

get_qmd_files <- function(user = "JihongZ", repo = "website-jihong",
                          path = "teaching/2025-01-13-Experiment-Design") {
  
  # Create the URL to your course materials on GitHub
  
  path <- readLines(here::here("course_materials/course_materials_path"))
  download_url <- paste0("https://raw.githubusercontent.com/",
                user,"/",
                repo,"/main/teaching/2025-01-13-Experiment-Design/",
                path)
  
  # Download each .qmd file
  course_content <- list()
  for (x in download_url) {
    resp <- GET(x)
    stop_for_status(resp)
    
    # Read file content
    content <- readLines(textConnection(content(resp, "text", encoding="UTF-8")), warn = FALSE)
    content <- paste(content, collapse = "\n")
    
    # Extract file name without extension
    file_name <- basename(x)
    file_name <- sub("\\.qmd$", "", file_name)
    
    # Store in our content list
    course_content[[file_name]] <- list(
      name = file_name,
      path = x,
      content = content,
      type = ifelse(grepl("syllabus", file_name, ignore.case = TRUE), 
                    "syllabus", "lecture"))
  }
  
  return(course_content)
}


# Function to read and process markdown files
# process_course_materials <- function(directory = "./course_materials") {
#   # Get all markdown files
#   files <- list.files(directory, pattern = "\\.qmd$", full.names = TRUE, recursive = TRUE)
# 
#   # Process each file
#   course_content <- list()
# 
#   for (file_path in files) {
#     # Read file content
#     content <- readLines(file_path, warn = FALSE)
#     content <- paste(content, collapse = "\n")
# 
#     # Extract file name without extension
#     file_name <- basename(file_path)
#     file_name <- sub("\\.qmd$", "", file_name)
# 
#     # Store in our content list
#     course_content[[file_name]] <- list(
#       path = file_path,
#       content = content,
#       type = ifelse(grepl("syllabus", file_name, ignore.case = TRUE),
#                     "syllabus", "lecture")
#     )
#   }
# 
#   return(course_content)
# }
# course_content <- process_course_materials(directory = "course_materials")


# Step 4: Implement the Context Manager -----------------------------------

# Create a context manager to handle course materials and conversation history
create_context_manager <- function(course_materials) {
  # Initialize context
  context <- list(
    course_materials = course_materials,
    conversation_history = list(),
    max_history_length = 10,
    max_tokens = 3000
  )
  
  # Simple token estimator
  estimate_tokens <- function(text) {
    return(ceiling(nchar(text) / 4))
  }
  
  # Add a message to conversation history
  add_message = function(role, content) {
    context$conversation_history <<- c(
      context$conversation_history,
      list(list(role = role, content = content))
    )
    
    # Trim history if needed
    if (length(context$conversation_history) > context$max_history_length) {
      context$conversation_history <<- context$conversation_history[
        (length(context$conversation_history) - context$max_history_length + 1):
          length(context$conversation_history)
      ]
    }
  }
  
  
  
  # Generate messages for the API call
  get_messages = function(query) {
    # Get relevant materials
    # Get relevant course materials for a query
    get_relevant_materials = function(query) {
      
      # Simple relevance scoring based on term frequency
      query_terms <- unlist(strsplit(tolower(query), "\\W+"))
      query_terms <- query_terms[nchar(query_terms) > 2]
      
      relevant_materials <- lapply(context$course_materials, function(material) {
        content_lower <- tolower(material$content)
        score <- sum(sapply(query_terms, function(term) {
          str_count(content_lower, term)
        }))
        
        return(list(
          name = material$path,
          type = material$type,
          content = material$content,
          score = score
        ))
      })
      
      # Sort by relevance score
      relevant_materials <- relevant_materials[order(
        sapply(relevant_materials, function(x) x$score), 
        decreasing = TRUE
      )]
      
      # Return top 2 most relevant materials
      return(relevant_materials[1:min(2, length(relevant_materials))])
    }
    
    relevant_materials <- get_relevant_materials(query)
    
    # Create system message with relevant course materials
    system_content <- paste(
      "You are an AI Teaching Assistant for a course. Use the following course materials to answer student questions.",
      "Only use information from these materials. If you don't know the answer, say so.",
      "Be helpful, clear, and educational in your responses.",
      "\n\n--- COURSE MATERIALS ---\n\n",
      sep = "\n"
    )
    # Add relevant materials to system message
    for (material in relevant_materials) {
      if (material$score > 0) {
        material_header <- paste0("\n## ", basename(material$name), " (", material$type, ")\n")
        system_content <- paste0(system_content, material_header, material$content, "\n\n")
      }
    }
    
    # Construct messages array
    messages <- list(list(role = "system", content = system_content))
    
    # Add conversation history
    messages <- c(messages, context$conversation_history)
    
    # Add current query
    messages <- c(messages, list(list(role = "user", content = query)))
    
    return(messages)
  }
  
  # Clear conversation history
  clear_history = function() {
    context$conversation_history <<- list()
  }
  # Return context management functions
  return(list(
    add_message = add_message, 
    get_messages = get_messages,
    clear_history = clear_history
  ))
}

# Step 5: Implement the OpenAI API Client ---------------------------------

# Create OpenAI API client
create_openai_client <- function(model = "gpt-4") {
  return(function(messages, temperature = 0.7) {
    response <- POST(
      url = "https://api.openai.com/v1/chat/completions",
      add_headers(
        "Content-Type" = "application/json",
        "Authorization" = paste("Bearer", Sys.getenv("OPENAI_API_KEY"))
      ),
      body = toJSON(list(
        model = model,
        messages = messages,
        temperature = temperature
      ), auto_unbox = TRUE),
      encode = "json"
    )
    
    # Check for errors
    if (http_error(response)) {
      error_message <- content(response, "parsed")$error$message
      stop("API error: ", error_message)
    }
    
    # Extract and return the content
    return(content(response, "parsed")$choices[[1]]$message$content)
  })
}


# Step 6: Create the AI Teaching Assistant --------------------------------

# Create the AI Teaching Assistant
create_ai_ta <- function(user="JihongZ", repo="website-jihong", 
                         model = "gpt-4") {
  # Process course materials
  course_materials <- get_qmd_files(user=user, repo=repo)
  
  # Create context manager
  context <- create_context_manager(course_materials)
  
  # Create OpenAI client
  openai_client <- create_openai_client(model)
  
  # Create logger
  log_interaction <- function(query, response) {
    log_entry <- list(
      timestamp = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      query = query,
      response = response
    )
    
    log_file <- file.path("ai_ta/logs", format(Sys.Date(), "%Y-%m-%d"), "interactions.jsonl")
    dir.create(dirname(log_file), showWarnings = FALSE, recursive = TRUE)
    
    write(toJSON(log_entry, auto_unbox = TRUE), log_file, append = TRUE)
  }
  
  # Return the AI TA interface
  return(list(
    # Ask a question
    ask = function(query, temperature = 0.7) {
      # Get messages with context
      messages <- context$get_messages(query)
      
      # Call OpenAI API
      response <- openai_client(messages, temperature)
      
      # Update conversation history
      context$add_message("user", query)
      context$add_message("assistant", response)
      
      # Log interaction
      log_interaction(query, response)
      
      return(response)
    },
    
    # Start a new conversation
    new_conversation = function() {
      context$clear_history()
      return("Started a new conversation.")
    },
    
    # List available course materials
    list_materials = function() {
      materials <- names(course_materials)
      return(materials)
    }
  ))
}


# Step 7: Create a Simple CLI Interface -----------------------------------

# Create a simple command-line interface
run_ai_ta_cli <- function(user="JihongZ", repo="website-jihong", model = "gpt-4") {
  # Initialize the AI TA
  cat("Initializing AI Teaching Assistant...\n")
  ai_ta <- create_ai_ta(user=user, repo=repo, model = model)
  
  # Welcome message
  cat("\nAI Teaching Assistant initialized!\n")
  cat("Type your questions about the course, or type 'exit' to quit.\n")
  cat("Type 'new' to start a new conversation.\n")
  cat("Type 'materials' to list available course materials.\n\n")
  
  # Main interaction loop
  while (TRUE) {
    # Get user input
    cat("Tell me your question: ")
    query <- readline()
    
    # Check for special commands
    if (tolower(query) == "exit") {
      cat("Goodbye!\n")
      break
    } else if (tolower(query) == "new") {
      result <- ai_ta$new_conversation()
      cat(result, "\n\n")
    } else if (tolower(query) == "materials") {
      materials <- ai_ta$list_materials()
      cat("Available course materials:\n")
      cat(paste("- ", materials, collapse = "\n"), "\n\n")
    } else {
      # Process regular query
      cat("Thinking...\n")
      tryCatch({
        response <- ai_ta$ask(query)
        cat("\nAI TA: ", response, "\n\n", sep = "")
      }, error = function(e) {
        cat("\nError: ", e$message, "\n\n", sep = "")
      })
    }
  }
}


# Run the model! ----------------------------------------------------------
run_ai_ta_cli(model = "gpt-4.1-mini")
