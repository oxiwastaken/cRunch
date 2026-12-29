# tool for board visualizations, creates a breakthrough board of set
# dimension and translates it to a hexadecimal word for Word64 literals
# in SML

from cmu_graphics import *

CELL = 50
MARGIN = 40
ROWS = 8
COLS = 8
BIT_MARGIN = 10

# initializes rows & cols and board positions for black/white
def onAppStart(app):
    app.rows = 8
    app.cols = 8
    app.white = 0xFFFF
    app.black = 0xFFFF000000000000
    app.height = 540
    app.width = 480

# checks if a square is in bounds
def inBounds(app, row, col):
    return (0 <= row < app.rows and 0 <= col < app.cols)

# word with only bit at (row, col) set
def squareBit(row, col):
    return 1 << (8 * row + col)

# top left pixel of the square at (row, col)
def squareCorner(app, row, col):
    return (MARGIN + CELL * col, app.height - MARGIN - CELL * (row + 1))

# given pixel (x, y), translate to a (row, col) or None if not in bounds
def squareAt(app, x, y):
    if (x < MARGIN or x >= (MARGIN + app.cols * CELL)
        or y < (app.height - MARGIN - app.rows * CELL)
        or y >= (app.height - MARGIN)):
        return None
    return ((app.height - MARGIN - 1 - y) // CELL, (x - MARGIN) // CELL)

# draws a square with a pawn if one is present
# Square color is gray, if out of bounds
#                 red, if invalid pawn placement
#                 checkered, otherwise
def drawSquare(app, row, col):
    color  = ""
    bitSet = squareBit(row, col)
    if (inBounds(app, row, col)):
        if (bitSet & app.white & app.black):
            color = "red"
        elif ((row + col) % 2 == 0):
            color = "tan"
        else:
            color = "wheat"
    else:
        if (bitSet & (app.white | app.black)):
            color = "red"
        else:
            color = "grey"
    left, top = squareCorner(app, row, col)
    drawRect(left, top, CELL, CELL, fill = color)

    pawnColor = ""
    if (bitSet & app.white):
        pawnColor = "white"
    elif (bitSet & app.black):
        pawnColor = "black"
    if (pawnColor):
        pawnBorder = None
        if (pawnColor == "white"):
            pawnBorder = "black"
        drawCircle(left + CELL // 2, top + CELL // 2, CELL // 3, fill = pawnColor, border = pawnBorder)

    drawLabel(f"{8 * row + col}", left + BIT_MARGIN, top + BIT_MARGIN)

# draws all 64 squares, with the board size and both words above them
def redrawAll(app):
    for row in range(ROWS):
        for col in range(COLS):
            drawSquare(app, row, col)
    drawLabel(f"Size: {app.cols}x{app.rows}", app.width // 2, 25)
    drawLabel(f"White: 0wx{app.white:X}", app.width // 2, 50)
    drawLabel(f"Black: 0wx{app.black:X}", app.width // 2, 75)

# cycles the clicked square from empty to white to black to empty
def onMousePress(app, x, y):
    square = squareAt(app, x, y)
    if (square == None):
        return
    row, col = square
    bitSet = squareBit(row, col)
    if (bitSet & app.white):
        app.white ^= bitSet
        app.black |= bitSet
    elif (bitSet & app.black):
        app.black ^= bitSet
    else:
        app.white |= bitSet

# asks for a word in hex, such as 0wx707 or 707, or None if it isn't valid
def readWord(app, prompt):
    text = app.getTextInput(prompt)
    try:
        return int(text.replace("0wx", ""), 16)
    except ValueError:
        return None

# arrow keys change the board size, w/b read in a word,
# r clears the board, p prints both words
def onKeyPress(app, key):
    if (key == "left"):
        app.cols = max(app.cols - 1, 1)
    elif (key == "right"):
        app.cols = min(app.cols + 1, COLS)
    elif (key == "down"):
        app.rows = max(app.rows - 1, 4)
    elif (key == "up"):
        app.rows = min(app.rows + 1, ROWS)
    elif (key == "w"):
        word = readWord(app, "White word:")
        if (word != None):
            app.white = word
    elif (key == "b"):
        word = readWord(app, "Black word:")
        if (word != None):
            app.black = word
    elif (key == "r"):
        app.white = 0
        app.black = 0
    elif (key == "p"):
        print(f"white = 0wx{app.white:X}")
        print(f"black = 0wx{app.black:X}")


runApp()
