library(shiny)

gcd <- function(a, b) {
  while (b != 0) {
    remainder <- a %% b
    a <- b
    b <- remainder
  }
  a
}

generate_question <- function(type, grade = 6) {
  grade <- as.integer(grade)

  if (grade == 1) {
    addition_range <- c(0, 10)
    subtraction_range <- c(0, 20)
  } else if (grade == 2) {
    addition_range <- c(10, 99)
    subtraction_range <- c(20, 99)
  } else if (grade == 3) {
    addition_range <- c(100, 999)
    subtraction_range <- c(100, 999)
  } else if (grade == 4) {
    addition_range <- c(100, 9999)
    subtraction_range <- c(1000, 9999)
  } else {
    addition_range <- c(100, 999)
    subtraction_range <- c(300, 999)
  }

  switch(
    type,
    addition = {
      if (grade == 1) {
        a <- sample(addition_range[1]:addition_range[2], 1)
        b <- sample(0:(20 - a), 1)
      } else {
        a <- sample(addition_range[1]:addition_range[2], 1)
        b <- sample(addition_range[1]:addition_range[2], 1)
      }
      list(text = paste("What is", a, "+", b, "?"), answer = a + b)
    },
    subtraction = {
      a <- sample(subtraction_range[1]:subtraction_range[2], 1)
      if (grade == 1) {
        b <- sample(0:a, 1)
      } else if (grade == 2) {
        b <- sample(10:a, 1)
      } else if (grade == 3) {
        b <- sample(10:a, 1)
      } else if (grade == 4) {
        b <- sample(100:a, 1)
      } else {
        b <- sample(100:299, 1)
      }
      list(text = paste("What is", a, "-", b, "?"), answer = a - b)
    },
    multiplication = {
      if (grade == 2) {
        a <- sample(2:5, 1)
        b <- sample(2:10, 1)
      } else if (grade == 3) {
        a <- sample(2:10, 1)
        b <- sample(2:10, 1)
      } else {
        a <- sample(11:99, 1)
        b <- sample(2:9, 1)
      }
      list(text = paste("What is", a, "×", b, "?"), answer = a * b)
    },
    division = {
      max_factor <- if (grade == 3) 10 else 12
      divisor <- sample(2:max_factor, 1)
      quotient <- sample(2:max_factor, 1)
      dividend <- divisor * quotient
      list(
        text = paste("What is", dividend, "÷", divisor, "?"),
        answer = quotient
      )
    },
    percentage = {
      percentage <- sample(c(10, 20, 25, 50, 75), 1)
      whole <- sample(2:20, 1) * (100 / percentage)
      list(
        text = paste("What is", percentage, "% of", whole, "?"),
        answer = percentage * whole / 100
      )
    },
    fraction = {
      fractions <- if (grade == 4) {
        c("1/2", "1/3", "1/4", "2/3", "3/4")
      } else {
        c("1/2", "1/3", "1/4", "2/3", "3/4", "1/5", "2/5",
          "3/5", "4/5", "1/10", "3/10", "7/10")
      }
      fraction <- sample(fractions, 1)
      numerator <- as.integer(sub("/.*", "", fraction))
      denominator <- as.integer(sub(".*/", "", fraction))
      whole <- sample(2:12, 1) * denominator
      list(
        text = paste("What is", fraction, "of", whole, "?"),
        answer = numerator * whole / denominator
      )
    },
    decimal_addition = {
      a <- sample(1:9, 1) + sample(0:9, 1) / 10
      b <- sample(1:9, 1) + sample(0:9, 1) / 10
      list(
        text = paste(
          "What is",
          formatC(a, format = "f", digits = 1),
          "+",
          formatC(b, format = "f", digits = 1),
          "?"
        ),
        answer = round(a + b, 1)
      )
    },
    decimal_multiplication = {
      factor <- sample(c(0.1, 0.2, 0.25, 0.5), 1)
      whole <- switch(
        as.character(factor),
        "0.1" = sample(10:90, 1),
        "0.2" = sample(2:10, 1) * 5,
        "0.25" = sample(4:40, 1) * 4,
        "0.5" = sample(2:40, 1) * 2
      )
      list(
        text = paste(
          "What is",
          formatC(factor, format = "f", digits = 2, drop0trailing = TRUE),
          "×",
          whole,
          "?"
        ),
        answer = factor * whole
      )
    },
    order_of_operations = {
      a <- sample(2:9, 1)
      b <- sample(2:9, 1)
      c <- sample(2:9, 1)
      template <- sample(1:3, 1)
      if (template == 1) {
        list(
          text = paste("What is", a, "+", b, "×", c, "?"),
          answer = a + b * c
        )
      } else if (template == 2) {
        list(
          text = paste("What is", a, "×", b, "-", c, "?"),
          answer = a * b - c
        )
      } else {
        list(
          text = paste("What is (", a, "+", b, ") ×", c, "?"),
          answer = (a + b) * c
        )
      }
    },
    square = {
      a <- sample(2:12, 1)
      list(text = paste("What is", a, "squared?"), answer = a^2)
    },
    average = {
      average <- sample(10:40, 1)
      offset <- sample(2:10, 1)
      list(
        text = paste(
          "What is the average of",
          average - offset,
          ",",
          average,
          "and",
          average + offset,
          "?"
        ),
        answer = average
      )
    },
    lcm = {
      a <- sample(2:12, 1)
      b <- sample(2:12, 1)
      list(
        text = paste("What is the LCM of", a, "and", b, "?"),
        answer = a * b / gcd(a, b)
      )
    }
  )
}

generate_question_set <- function(n, grade = 6) {
  grade <- as.integer(grade)
  types <- switch(
    as.character(grade),
    "1" = c("addition", "subtraction"),
    "2" = c("addition", "subtraction", "multiplication"),
    "3" = c("addition", "subtraction", "multiplication", "division"),
    "4" = c(
      "addition", "subtraction", "multiplication", "division", "fraction"
    ),
    "5" = c(
      "addition", "subtraction", "multiplication", "division", "fraction",
      "decimal_addition", "decimal_multiplication", "percentage",
      "order_of_operations"
    ),
    "6" = c(
      "addition", "subtraction", "multiplication", "division",
      "percentage", "fraction", "decimal_addition",
      "decimal_multiplication", "order_of_operations", "square",
      "average", "lcm"
    )
  )
  if (is.null(types)) {
    stop("Grade must be from 1 to 6.")
  }

  selected_types <- sample(types, n, replace = TRUE)
  questions <- lapply(selected_types, generate_question, grade = grade)

  data.frame(
    text = vapply(questions, `[[`, character(1), "text"),
    answer = vapply(questions, `[[`, numeric(1), "answer"),
    type = selected_types,
    stringsAsFactors = FALSE
  )
}

format_answer <- function(value) {
  vapply(
    value,
    function(x) {
      if (is.na(x)) {
        "No answer"
      } else {
        formatC(x, format = "f", digits = 2, drop0trailing = TRUE)
      }
    },
    character(1)
  )
}

format_timer <- function(seconds) {
  minutes <- floor(seconds / 60)
  remaining_seconds <- floor(seconds %% 60)
  sprintf("%02d:%02d", minutes, remaining_seconds)
}

question_card <- function(i, question, set_id, disabled = FALSE,
                          answer = NA_real_) {
  input_ui <- if (disabled) {
    tags$input(
      type = "number",
      id = paste0("answer_", i),
      class = "form-control",
      value = if (is.na(answer)) "" else answer,
      step = "any",
      disabled = "disabled"
    )
  } else {
    numericInput(
      paste0("answer_", i),
      "Your answer",
      value = NULL,
      step = "any",
      width = "100%"
    )
  }

  tags$div(
    class = "question-card",
    tags$div(class = "question-number", paste0(i, ".")),
    tags$div(class = "question-text", question$text),
    tags$div(
      class = "mental-answer",
      `data-set-id` = set_id,
      `data-question-id` = i,
      input_ui
    )
  )
}

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body { background: #f4f7fb; }
      .app-header {
        background: #173b57;
        color: white;
        padding: 24px;
        border-radius: 10px;
        margin: 18px 0 16px;
      }
      .app-header h1 { margin-top: 0; font-size: 32px; }
      .app-header p { margin-bottom: 0; opacity: 0.9; }
      .sticky-controls {
        position: sticky;
        top: 0;
        z-index: 1000;
        background: #f4f7fb;
        padding: 12px 0 8px;
        box-shadow: 0 3px 8px rgba(23, 59, 87, 0.12);
      }
      .sticky-controls .form-group { margin-bottom: 0; }
      .timer-panel {
        background: white;
        border: 1px solid #d9e2ec;
        border-radius: 10px;
        padding: 18px;
        margin-top: 18px;
        text-align: center;
      }
      .timer-panel h3 { margin: 6px 0 12px; font-size: 34px; color: #173b57; }
      .action-bar { margin: 25px 0 0; }
      .action-bar .btn { margin-right: 10px; }
      .question-card {
        background: white;
        border: 1px solid #d9e2ec;
        border-radius: 8px;
        padding: 16px;
        margin-bottom: 14px;
        min-height: 150px;
      }
      .question-number {
        color: #5f6c7b;
        font-weight: 700;
        margin-bottom: 4px;
      }
      .question-text {
        font-size: 19px;
        font-weight: 600;
        min-height: 52px;
        margin-bottom: 8px;
      }
      .question-card .form-group { margin-bottom: 0; }
      .question-card .control-label { font-size: 13px; color: #5f6c7b; }
      .results-panel {
        background: white;
        border: 1px solid #d9e2ec;
        border-radius: 10px;
        padding: 20px;
        margin: 24px 0;
      }
      .results-panel h3 { color: #173b57; }
      .results-panel table { margin-top: 16px; }
    ")),
    tags$script(HTML("
      (function() {
        var activeQuestionTimers = {};

        document.addEventListener('focusin', function(event) {
          var wrapper = event.target.closest('.mental-answer');
          if (!wrapper) return;

          var key = wrapper.dataset.setId + ':' + wrapper.dataset.questionId;
          activeQuestionTimers[key] = performance.now();
        });

        document.addEventListener('focusout', function(event) {
          var wrapper = event.target.closest('.mental-answer');
          if (!wrapper) return;

          var key = wrapper.dataset.setId + ':' + wrapper.dataset.questionId;
          if (activeQuestionTimers[key] === undefined) return;

          Shiny.setInputValue('question_time', {
            set_id: Number(wrapper.dataset.setId),
            question_id: Number(wrapper.dataset.questionId),
            elapsed: (performance.now() - activeQuestionTimers[key]) / 1000
          }, {priority: 'event'});

          delete activeQuestionTimers[key];
        });

        function registerScrollHandler() {
          Shiny.addCustomMessageHandler('scrollToResults', function() {
            var attempts = 0;

            function scrollWhenReady() {
              var results = document.getElementById('results_anchor');
              if (results) {
                results.scrollIntoView({behavior: 'smooth', block: 'start'});
              } else if (attempts < 20) {
                attempts += 1;
                setTimeout(scrollWhenReady, 50);
              }
            }

            setTimeout(scrollWhenReady, 50);
          });
        }

        if (window.Shiny && window.Shiny.addCustomMessageHandler) {
          registerScrollHandler();
        } else {
          document.addEventListener('shiny:connected', registerScrollHandler);
        }
      })();
    "))
  ),

  div(
    class = "app-header",
    h1("Mental Math Exercises"),
    p("Solve every question on this page. Each new set has 20 randomly 
      generated questions.")
  ),

  div(
    class = "sticky-controls",
    fluidRow(
      column(
        3,
        selectInput(
          "grade",
          " ",
          choices = c(
            "Select your grade level" = "",
            setNames(1:6, paste("Grade", 1:6))
          ),
          selected = ""
        ),
      ),
      column(
        5,
        div(
          class = "action-bar",
          actionButton(
            "submit",
            "Submit Answers",
            class = "btn-primary",
            onclick = "document.activeElement.blur();"
          ),
          actionButton("new_set", "New Practice Set", class = "btn-secondary")
        )
      ),
      column(
        4,
        div(
          class = "timer-panel",
          tags$strong("Total time"),
          h3(textOutput("total_timer", inline = TRUE)),
          textOutput("set_size")
        )
      )
    )
  ),

  uiOutput("questions_ui"),
  uiOutput("results_ui")
)

server <- function(input, output, session) {
  question_set <- reactiveVal(NULL)
  question_set_id <- reactiveVal(0)
  start_time <- reactiveVal(NULL)
  completion_time <- reactiveVal(NULL)
  completed <- reactiveVal(FALSE)

  timers <- reactiveValues(elapsed = numeric(0))
  results <- reactiveValues(
    answers = NULL,
    correct = NULL,
    score = NULL,
    elapsed = NULL,
    question_set = NULL
  )

  start_new_set <- function() {
    grade <- isolate(input$grade)
    if (is.null(grade) || grade == "") {
      return()
    }

    n <- 20
    questions <- generate_question_set(n, grade)

    question_set(questions)
    question_set_id(isolate(question_set_id()) + 1)
    timers$elapsed <- rep(0, n)
    start_time(Sys.time())
    completion_time(NULL)
    completed(FALSE)

    results$answers <- NULL
    results$correct <- NULL
    results$score <- NULL
    results$elapsed <- NULL
    results$question_set <- NULL
  }

  observeEvent(input$new_set, {
    req(input$grade)
    start_new_set()
  })

  observeEvent(input$grade, {
    req(input$grade)
    start_new_set()
  }, ignoreInit = TRUE)

  
  observeEvent(input$question_time, {
    event <- input$question_time
    req(
      !is.null(event),
      event$set_id == question_set_id(),
      is.finite(as.numeric(event$elapsed)),
      as.numeric(event$elapsed) >= 0
    )

    question_id <- as.integer(event$question_id)
    if (question_id >= 1 && question_id <= length(timers$elapsed)) {
      timers$elapsed[question_id] <- (
        timers$elapsed[question_id] + as.numeric(event$elapsed)
      )
    }
  })

  elapsed_total <- reactive({
    invalidateLater(250, session)

    if (is.null(start_time())) {
      return(0)
    }

    if (completed()) {
      completion_time()
    } else {
      as.numeric(difftime(Sys.time(), start_time(), units = "secs"))
    }
  })

  output$total_timer <- renderText({
    format_timer(elapsed_total())
  })

  output$set_size <- renderText({
    questions <- question_set()
    req(questions)
    paste(nrow(questions), "questions")
  })

  output$questions_ui <- renderUI({
    questions <- question_set()
    req(questions)

    set_id <- question_set_id()
    is_completed <- completed()
    answers <- results$answers

    cards <- lapply(seq_len(nrow(questions)), function(i) {
      answer <- if (is_completed && !is.null(answers)) answers[i] else NA_real_
      question_card(
        i,
        questions[i, ],
        set_id,
        disabled = is_completed,
        answer = answer
      )
    })

    split_point <- ceiling(length(cards) / 2)
    fluidRow(
      column(6, cards[seq_len(split_point)]),
      column(6, cards[seq.int(split_point + 1, length(cards))])
    )
  })

  observeEvent(input$submit, {
    req(!completed())
    questions <- question_set()
    req(questions)

    answers <- vapply(
      seq_len(nrow(questions)),
      function(i) {
        value <- input[[paste0("answer_", i)]]
        if (is.null(value) || is.na(value)) NA_real_ else as.numeric(value)
      },
      numeric(1)
    )

    correct <- !is.na(answers) &
      abs(answers - questions$answer) < 1e-7

    results$answers <- answers
    results$correct <- correct
    results$score <- sum(correct)
    results$elapsed <- timers$elapsed
    results$question_set <- questions

    completion_time(as.numeric(difftime(
      Sys.time(),
      start_time(),
      units = "secs"
    )))
    completed(TRUE)
    session$sendCustomMessage("scrollToResults", list())
  })

  output$results_ui <- renderUI({
    req(completed())
    questions <- results$question_set
    req(questions)

    div(
      id = "results_anchor",
      class = "results-panel",
      h3(paste0("Score: ", results$score, " / ", nrow(questions))),
      p(paste0(
        "Total time: ",
        format_timer(completion_time()),
        " (",
        sprintf("%.1f", completion_time()),
        " seconds)"
      )),
      tableOutput("results_table")
    )
  })

  output$results_table <- renderTable(
    {
      req(completed())
      questions <- results$question_set
      req(questions)

      data.frame(
        No = seq_len(nrow(questions)),
        Question = questions$text,
        "Your answer" = format_answer(results$answers),
        "Correct answer" = format_answer(questions$answer),
        Result = ifelse(results$correct, "Correct", "Incorrect"),
        "Time (seconds)" = sprintf("%.1f", results$elapsed),
        check.names = FALSE
      )
    },
    striped = TRUE,
    hover = TRUE,
    bordered = TRUE,
    align = "l"
  )
}

shinyApp(ui, server)
