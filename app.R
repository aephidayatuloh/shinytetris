library(shiny)
library(shinydashboard)

# ===== Konfigurasi papan =====
board_height <- 20
board_width  <- 10

# ===== Bentuk tetromino (logical matrices) =====
tetrominos <- list(
  I = matrix(TRUE, nrow = 1, ncol = 4),
  O = matrix(TRUE, nrow = 2, ncol = 2),
  T = matrix(c(0,1,0,
               1,1,1), nrow = 2, byrow = TRUE) == 1,
  S = matrix(c(0,1,1,
               1,1,0), nrow = 2, byrow = TRUE) == 1,
  Z = matrix(c(1,1,0,
               0,1,1), nrow = 2, byrow = TRUE) == 1,
  J = matrix(c(1,0,0,
               1,1,1), nrow = 2, byrow = TRUE) == 1,
  L = matrix(c(0,0,1,
               1,1,1), nrow = 2, byrow = TRUE) == 1
)

# ===== Utilitas game =====

# Rotasi 90° clockwise
rotate_piece <- function(piece) {
  t(piece[nrow(piece):1, , drop = FALSE])
}

# Cek tabrakan (batas papan atau blok yang sudah ada)
collision <- function(grid, piece, pos) {
  ph <- nrow(piece); pw <- ncol(piece)
  for (i in 1:ph) for (j in 1:pw) {
    if (piece[i, j]) {
      y <- pos[1] + i - 1
      x <- pos[2] + j - 1
      if (y < 1 || y > nrow(grid) || x < 1 || x > ncol(grid) || grid[y, x]) {
        return(TRUE)
      }
    }
  }
  FALSE
}

# Tempelkan piece ke grid
place_piece <- function(grid, piece, pos) {
  ph <- nrow(piece); pw <- ncol(piece)
  for (i in 1:ph) for (j in 1:pw) {
    if (piece[i, j]) {
      grid[pos[1] + i - 1, pos[2] + j - 1] <- TRUE
    }
  }
  grid
}

# Hapus baris penuh
clear_lines <- function(grid) {
  full_lines <- apply(grid, 1, all)
  n_cleared  <- sum(full_lines)
  if (n_cleared > 0) {
    grid <- rbind(
      matrix(FALSE, nrow = n_cleared, ncol = ncol(grid)),
      grid[!full_lines, , drop = FALSE]
    )
  }
  list(grid = grid, cleared = n_cleared)
}

# Spawn piece baru
spawn_piece <- function() {
  shape_name <- sample(names(tetrominos), 1)
  shape <- tetrominos[[shape_name]]
  pos   <- c(1, as.integer((board_width - ncol(shape)) / 2) + 1)
  list(shape = shape, pos = pos, name = shape_name)
}

# Rotasi dengan wall kick
try_rotate_with_kick <- function(grid, piece, pos) {
  rotated <- rotate_piece(piece)
  if (!collision(grid, rotated, pos)) {
    return(list(shape = rotated, pos = pos))
  }
  # kick kiri
  if (!collision(grid, rotated, pos + c(0, -1))) {
    return(list(shape = rotated, pos = pos + c(0, -1)))
  }
  # kick kanan
  if (!collision(grid, rotated, pos + c(0, 1))) {
    return(list(shape = rotated, pos = pos + c(0, 1)))
  }
  NULL
}

# Level calculation
get_level <- function(lines_cleared) {
  floor(lines_cleared / 10) + 1
}

# Speed calculation
get_speed <- function(level) {
  max(100, 800 - (level - 1) * 100)
}

# ===== UI =====
ui <- fluidPage(
  tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$style(HTML("
      * { box-sizing: border-box; }
      body { 
        font-family: 'Arial', sans-serif; 
        background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
        margin: 0;
        min-height: 100vh;
        padding: 10px;
      }
      .tetris-container { 
        background: rgba(255,255,255,0.95); 
        border-radius: 15px; 
        padding: 20px; 
        margin: 0 auto;
        max-width: 800px;
        box-shadow: 0 8px 32px rgba(0,0,0,0.1);
        display: flex;
        flex-direction: column;
      }
      .game-header {
        text-align: center;
        color: #333;
        font-size: 2em;
        font-weight: bold;
        margin-bottom: 20px;
        text-shadow: 2px 2px 4px rgba(0,0,0,0.1);
      }
      .game-content {
        display: flex;
        gap: 20px;
        align-items: flex-start;
        justify-content: center;
      }
      .game-board-container { 
        flex: 0 0 auto;
      }
      .game-board { 
        border: 3px solid #333; 
        border-radius: 8px; 
        background: #f0f0f0;
        box-shadow: inset 0 2px 8px rgba(0,0,0,0.1);
        width: 300px;
        height: 600px;
      }
      .game-controls {
        flex: 1;
        min-width: 250px;
        max-width: 350px;
        display: flex;
        flex-direction: column;
        gap: 15px;
      }
      .stats-panel {
        background: linear-gradient(145deg, #e6f3ff, #cce7ff);
        border-radius: 10px;
        padding: 15px;
        border: 1px solid #b3d9ff;
        display: flex;
        justify-content: space-between;
        text-align: center;
      }
      .stat-item {
        display: flex;
        flex-direction: column;
        align-items: center;
        flex: 1;
      }
      .stat-label {
        font-size: 0.9em;
        color: #666;
        margin-bottom: 5px;
        font-weight: bold;
      }
      .stat-value {
        font-size: 1.2em;
        font-weight: bold;
        margin: 0;
      }
      .score-value { color: #007bff; }
      .level-value { color: #28a745; }
      .lines-value { color: #dc3545; }
      .control-buttons {
        display: flex;
        gap: 10px;
        justify-content: center;
      }
      .next-piece-container {
        background: #f8f9fa;
        border: 2px solid #dee2e6;
        border-radius: 8px;
        padding: 15px;
        text-align: center;
      }
      .next-piece-title {
        margin: 0 0 10px 0;
        font-size: 1.1em;
        font-weight: bold;
      }
      .mobile-controls {
        display: flex;
        flex-direction: column;
        gap: 10px;
        align-items: center;
      }
      .mobile-controls-title {
        margin: 0 0 10px 0;
        font-size: 1.1em;
        font-weight: bold;
        text-align: center;
      }
      .mobile-rotate {
        margin-bottom: 10px;
      }
      .mobile-arrows {
        display: flex;
        gap: 8px;
        margin-bottom: 10px;
      }
      .mobile-drop {
        margin-top: 5px;
      }
      .control-btn {
        padding: 12px 20px;
        font-size: 16px;
        border: none;
        border-radius: 8px;
        background: #007bff;
        color: white;
        cursor: pointer;
        transition: all 0.2s;
        font-weight: bold;
        box-shadow: 0 2px 4px rgba(0,0,0,0.1);
      }
      .control-btn:hover {
        background: #0056b3;
        transform: translateY(-2px);
        box-shadow: 0 4px 8px rgba(0,0,0,0.15);
      }
      .control-btn:active {
        transform: translateY(0);
      }
      .btn-start {
        background: #28a745;
        padding: 15px 25px;
        font-size: 18px;
      }
      .btn-start:hover {
        background: #218838;
      }
      .btn-pause {
        background: #ffc107;
        color: #333;
      }
      .btn-pause:hover {
        background: #e0a800;
      }
      .btn-move {
        width: 50px;
        height: 50px;
        padding: 0;
        font-size: 18px;
        display: flex;
        align-items: center;
        justify-content: center;
      }
      .btn-rotate {
        width: 60px;
        height: 50px;
        font-size: 20px;
      }
      .btn-drop {
        background: #dc3545;
        padding: 10px 20px;
        font-size: 14px;
      }
      .btn-drop:hover {
        background: #c82333;
      }
      .instructions {
        background: #f8f9fa;
        border-radius: 8px;
        padding: 15px;
        font-size: 0.9em;
        line-height: 1.4;
      }
      .instructions-title {
        font-weight: bold;
        margin: 0 0 8px 0;
        color: #333;
      }
      .instructions p {
        margin: 0 0 5px 0;
      }
      .level-progression {
        margin-top: 10px;
        padding-top: 10px;
        border-top: 1px solid #dee2e6;
      }
      
      /* Mobile Responsive */
      @media (max-width: 768px) {
        .tetris-container {
          padding: 15px;
          margin: 5px;
        }
        .game-header {
          font-size: 1.5em;
          margin-bottom: 15px;
        }
        .game-content {
          flex-direction: column;
          align-items: center;
          gap: 15px;
        }
        .game-board {
          width: 250px;
          height: 500px;
        }
        .game-controls {
          width: 100%;
          max-width: 300px;
        }
        .control-btn {
          padding: 10px 15px;
          font-size: 14px;
        }
        .btn-start {
          padding: 12px 20px;
          font-size: 16px;
        }
        .btn-move {
          width: 45px;
          height: 45px;
          font-size: 16px;
        }
        .btn-rotate {
          width: 55px;
          height: 45px;
          font-size: 18px;
        }
        .instructions {
          font-size: 0.8em;
          padding: 12px;
        }
      }
      
      @media (max-width: 480px) {
        .tetris-container {
          padding: 10px;
          margin: 2px;
        }
        .game-header {
          font-size: 1.3em;
        }
        .game-board {
          width: 220px;
          height: 440px;
        }
        .control-btn {
          padding: 8px 12px;
          font-size: 12px;
        }
        .btn-move {
          width: 40px;
          height: 40px;
          font-size: 14px;
        }
        .btn-rotate {
          width: 50px;
          height: 40px;
          font-size: 16px;
        }
        .stats-panel {
          padding: 10px;
        }
        .stat-value {
          font-size: 1.1em;
        }
      }
    ")),
    tags$script(HTML("
      // Sound system
      let audioContext;
      
      function initAudio() {
        if (!audioContext) {
          audioContext = new (window.AudioContext || window.webkitAudioContext)();
        }
      }
      
      function playSound(type) {
        if (!audioContext) initAudio();
        
        const oscillator = audioContext.createOscillator();
        const gainNode = audioContext.createGain();
        
        oscillator.connect(gainNode);
        gainNode.connect(audioContext.destination);
        
        switch(type) {
          case 'move':
            oscillator.frequency.setValueAtTime(200, audioContext.currentTime);
            gainNode.gain.setValueAtTime(0.1, audioContext.currentTime);
            gainNode.gain.exponentialRampToValueAtTime(0.01, audioContext.currentTime + 0.1);
            oscillator.start(audioContext.currentTime);
            oscillator.stop(audioContext.currentTime + 0.1);
            break;
            
          case 'rotate':
            oscillator.frequency.setValueAtTime(400, audioContext.currentTime);
            oscillator.frequency.linearRampToValueAtTime(600, audioContext.currentTime + 0.1);
            gainNode.gain.setValueAtTime(0.15, audioContext.currentTime);
            gainNode.gain.exponentialRampToValueAtTime(0.01, audioContext.currentTime + 0.15);
            oscillator.start(audioContext.currentTime);
            oscillator.stop(audioContext.currentTime + 0.15);
            break;
            
          case 'drop':
            oscillator.frequency.setValueAtTime(150, audioContext.currentTime);
            oscillator.frequency.exponentialRampToValueAtTime(50, audioContext.currentTime + 0.3);
            gainNode.gain.setValueAtTime(0.2, audioContext.currentTime);
            gainNode.gain.exponentialRampToValueAtTime(0.01, audioContext.currentTime + 0.3);
            oscillator.start(audioContext.currentTime);
            oscillator.stop(audioContext.currentTime + 0.3);
            break;
            
          case 'line_clear':
            [300, 400, 500, 600].forEach((freq, i) => {
              const osc = audioContext.createOscillator();
              const gain = audioContext.createGain();
              osc.connect(gain);
              gain.connect(audioContext.destination);
              
              osc.frequency.setValueAtTime(freq, audioContext.currentTime + i * 0.1);
              gain.gain.setValueAtTime(0.1, audioContext.currentTime + i * 0.1);
              gain.gain.exponentialRampToValueAtTime(0.01, audioContext.currentTime + i * 0.1 + 0.2);
              osc.start(audioContext.currentTime + i * 0.1);
              osc.stop(audioContext.currentTime + i * 0.1 + 0.2);
            });
            break;
            
          case 'game_over':
            oscillator.frequency.setValueAtTime(200, audioContext.currentTime);
            oscillator.frequency.exponentialRampToValueAtTime(100, audioContext.currentTime + 1);
            gainNode.gain.setValueAtTime(0.2, audioContext.currentTime);
            gainNode.gain.exponentialRampToValueAtTime(0.01, audioContext.currentTime + 1);
            oscillator.start(audioContext.currentTime);
            oscillator.stop(audioContext.currentTime + 1);
            break;
        }
      }
      
      document.addEventListener('click', initAudio, { once: true });
      document.addEventListener('keydown', initAudio, { once: true });
      
      // Keyboard controls
      document.addEventListener('keydown', function(e) {
        if(['ArrowUp','ArrowDown','ArrowLeft','ArrowRight',' '].indexOf(e.key) > -1) {
          e.preventDefault();
        }
        Shiny.setInputValue('key', e.key, {priority: 'event'});
      });
      
      Shiny.addCustomMessageHandler('playSound', function(soundType) {
        playSound(soundType);
      });
    "))
  ),
  
  div(class = "tetris-container",
    h1("🎮 TETRIS", class = "game-header"),
    
    div(class = "main-layout",
      div(class = "game-content",
        # Game board
        div(class = "game-board-container",
          div(
            plotOutput("tetris_plot", 
                      width = "100%", 
                      height = "100%"),
            class = "game-board"
          )
        ),
        
        # Controls panel
        div(class = "game-controls",
          # Stats panel
          div(class = "stats-panel",
            div(class = "stat-item",
              div("📊 Score", class = "stat-label"),
              h3(textOutput("score"), class = "stat-value score-value")
            ),
            div(class = "stat-item",
              div("🎯 Level", class = "stat-label"),
              h3(textOutput("level"), class = "stat-value level-value")
            ),
            div(class = "stat-item",
              div("📈 Lines", class = "stat-label"),
              h3(textOutput("lines_cleared"), class = "stat-value lines-value")
            )
          ),
          
          # Control buttons
          div(class = "control-buttons",
            actionButton("start", "🚀 Start", class = "control-btn btn-start"),
            actionButton("pause", "⏸️ Pause", class = "control-btn btn-pause")
          ),
          
          # Next piece preview
          div(class = "next-piece-container",
            h4("🔮 Next Piece", class = "next-piece-title"),
            div(style = "display: flex; justify-content: center;",
              plotOutput("next_piece_plot", width = "100px", height = "80px")
            )
          ),
          
          # Mobile controls
          div(class = "mobile-controls",
            h4("📱 Mobile Controls:", class = "mobile-controls-title"),
            div(class = "mobile-rotate",
              actionButton("rotate", "🔄", class = "control-btn btn-rotate")
            ),
            div(class = "mobile-arrows",
              actionButton("left", "⬅️", class = "control-btn btn-move"),
              actionButton("down", "⬇️", class = "control-btn btn-move"),
              actionButton("right", "➡️", class = "control-btn btn-move")
            ),
            div(class = "mobile-drop",
              actionButton("drop", "⬇️⬇️ Drop", class = "control-btn btn-drop")
            )
          )
        )
      ),
      
      # Instructions - will move to bottom on mobile
      div(class = "instructions",
        h4("🎯 How to Play:", class = "instructions-title"),
        p("⌨️ Keyboard: Arrow keys to move, Space to drop, P to pause"),
        p("📱 Mobile: Use buttons above"),
        p("🎮 Clear horizontal lines to score points!"),
        p("⚡ Level increases based on lines cleared!"),
        
        div(class = "level-progression",
          h5("📊 Level Progression:", class = "instructions-title"),
          p("Level 1: 0-9 lines | Level 2: 10-19 lines"),
          p("Level 3: 20-29 lines | Level 4: 30-39 lines"),
          p("Level 5+: Gets progressively harder!")
        )
      )
    )
  )
)

# ===== Server =====
server <- function(input, output, session) {
  # Game state
  grid         <- reactiveVal(matrix(FALSE, nrow = board_height, ncol = board_width))
  current_piece<- reactiveVal(NULL)
  current_pos  <- reactiveVal(NULL)
  next_piece   <- reactiveVal(NULL)
  game_running <- reactiveVal(FALSE)
  game_paused  <- reactiveVal(FALSE)
  score        <- reactiveVal(0)
  level        <- reactiveVal(1)
  lines_cleared<- reactiveVal(0)
  timer        <- reactiveVal(NULL)

  # Initialize next piece
  observeEvent(TRUE, {
    next_piece(spawn_piece())
  }, once = TRUE)

  # Start/Restart game
  observeEvent(input$start, {
    grid(matrix(FALSE, nrow = board_height, ncol = board_width))
    score(0)
    level(1)
    lines_cleared(0)
    game_running(TRUE)
    game_paused(FALSE)
    
    # Use next piece as current, generate new next
    current_piece(next_piece()$shape)
    current_pos(next_piece()$pos)
    next_piece(spawn_piece())
    
    # Check immediate game over
    if (collision(grid(), current_piece(), current_pos())) {
      game_running(FALSE)
      session$sendCustomMessage("playSound", "game_over")
      showModal(modalDialog("Game Over! 🎮", 
                          footer = actionButton("dismiss", "OK", class = "btn-primary"),
                          easyClose = TRUE))
    }
  })

  # Pause/Resume
  observeEvent(input$pause, {
    if (game_running()) {
      game_paused(!game_paused())
    }
  })

  # Helper functions
  move_piece <- function(direction) {
    piece <- current_piece(); pos <- current_pos()
    if (is.null(piece) || is.null(pos)) return()
    
    new_pos <- pos + direction
    if (!collision(grid(), piece, new_pos)) {
      current_pos(new_pos)
    }
  }
  
  rotate_current_piece <- function() {
    piece <- current_piece(); pos <- current_pos()
    if (is.null(piece) || is.null(pos)) return()
    
    kicked <- try_rotate_with_kick(grid(), piece, pos)
    if (!is.null(kicked)) {
      current_piece(kicked$shape)
      current_pos(kicked$pos)
    }
  }
  
  hard_drop <- function() {
    piece <- current_piece(); pos <- current_pos()
    if (is.null(piece) || is.null(pos)) return()
    
    new_pos <- pos
    repeat {
      candidate <- new_pos + c(1, 0)
      if (collision(grid(), piece, candidate)) break
      new_pos <- candidate
    }
    current_pos(new_pos)
  }

  # Mobile controls
  observeEvent(input$left, {
    if (!game_running() || game_paused()) return()
    move_piece(c(0, -1))
    session$sendCustomMessage("playSound", "move")
  })
  
  observeEvent(input$right, {
    if (!game_running() || game_paused()) return()
    move_piece(c(0, 1))
    session$sendCustomMessage("playSound", "move")
  })
  
  observeEvent(input$down, {
    if (!game_running() || game_paused()) return()
    move_piece(c(1, 0))
    session$sendCustomMessage("playSound", "move")
  })
  
  observeEvent(input$rotate, {
    if (!game_running() || game_paused()) return()
    rotate_current_piece()
    session$sendCustomMessage("playSound", "rotate")
  })
  
  observeEvent(input$drop, {
    if (!game_running() || game_paused()) return()
    hard_drop()
    session$sendCustomMessage("playSound", "drop")
  })

  # Game timer
  observe({
    req(game_running())
    req(!game_paused())
    
    current_level <- get_level(lines_cleared())
    speed <- get_speed(current_level)
    level(current_level)
    
    invalidateLater(speed, session)
    
    isolate({
      piece <- current_piece(); pos <- current_pos()
      if (is.null(piece) || is.null(pos)) return()
      
      new_pos <- pos + c(1, 0)
      if (!collision(grid(), piece, new_pos)) {
        current_pos(new_pos)
      } else {
        # Lock piece
        g <- place_piece(grid(), piece, pos)
        cl <- clear_lines(g)
        grid(cl$grid)
        
        if (cl$cleared > 0) {
          score(score() + cl$cleared * 100 * level())
          lines_cleared(lines_cleared() + cl$cleared)
          session$sendCustomMessage("playSound", "line_clear")
        }
        
        # Spawn new piece
        current_piece(next_piece()$shape)
        current_pos(next_piece()$pos)
        next_piece(spawn_piece())
        
        if (collision(grid(), current_piece(), current_pos())) {
          game_running(FALSE)
          session$sendCustomMessage("playSound", "game_over")
          showModal(modalDialog(
            title = "Game Over! 🎮", 
            paste("Final Score:", score(), "| Level:", level(), "| Lines:", lines_cleared()),
            footer = actionButton("dismiss", "OK", class = "btn-primary"),
            easyClose = TRUE
          ))
        }
      }
    })
  })

  # Keyboard controls
  observeEvent(input$key, {
    req(game_running())
    if (game_paused()) return()
    
    key <- input$key
    if (key == "ArrowLeft") {
      move_piece(c(0, -1))
      session$sendCustomMessage("playSound", "move")
    } else if (key == "ArrowRight") {
      move_piece(c(0, 1))
      session$sendCustomMessage("playSound", "move")
    } else if (key == "ArrowDown") {
      move_piece(c(1, 0))
      session$sendCustomMessage("playSound", "move")
    } else if (key == "ArrowUp") {
      rotate_current_piece()
      session$sendCustomMessage("playSound", "rotate")
    } else if (key == " ") {
      hard_drop()
      session$sendCustomMessage("playSound", "drop")
    } else if (key == "p" || key == "P") {
      game_paused(!game_paused())
    }
  })

  # Dismiss modal
  observeEvent(input$dismiss, {
    removeModal()
  })

  # Render main game board
  output$tetris_plot <- renderPlot({
    g <- grid()
    pc <- current_piece()
    pos <- current_pos()

    # Combine active piece with grid
    vis <- g
    if (!is.null(pc) && !is.null(pos) && game_running() && !game_paused()) {
      vis <- place_piece(vis, pc, pos)
    }

    op <- par(mar = c(0, 0, 0, 0))
    on.exit(par(op))
    
    image(t(apply(vis, 2, rev)), col = c("white", "dodgerblue2"), axes = FALSE)
    graphics::grid(nx = board_width, ny = board_height, col = "grey80", lty = 1, lwd = 0.5)
    box(lwd = 3)
    
    if (game_paused()) {
      text(0.5, 0.5, "PAUSED", cex = 2.5, col = "red", font = 2)
    }
  })

  # Next piece preview
  output$next_piece_plot <- renderPlot({
    np <- next_piece()
    if (is.null(np)) return()
    
    preview_size <- 4
    preview_grid <- matrix(FALSE, nrow = preview_size, ncol = preview_size)
    
    piece <- np$shape
    ph <- nrow(piece); pw <- ncol(piece)
    start_row <- max(1, ceiling((preview_size - ph) / 2))
    start_col <- max(1, ceiling((preview_size - pw) / 2))
    
    for (i in 1:ph) for (j in 1:pw) {
      if (piece[i, j]) {
        r <- start_row + i - 1
        c <- start_col + j - 1
        if (r <= preview_size && c <= preview_size) {
          preview_grid[r, c] <- TRUE
        }
      }
    }
    
    op <- par(mar = c(0, 0, 0, 0))
    on.exit(par(op))
    image(t(apply(preview_grid, 2, rev)), col = c("white", "orange"), axes = FALSE)
    box(lwd = 2)
  }, width = 100, height = 80)

  # Output stats
  output$score <- renderText({
    format(score(), big.mark = ",")
  })
  
  output$level <- renderText({
    as.character(level())
  })
  
  output$lines_cleared <- renderText({
    as.character(lines_cleared())
  })
}

shinyApp(ui, server)