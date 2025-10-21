module Minesweeper
  ( CellState (..), -- cellState type
    Cell (..), -- cell type
    Board, -- board type
    GameStatus (..), -- game status type
    GameState (..), -- game state type
    initializeEmptyBoard,
    placeMines,
    calculateAdjacency,
    openCell,
    checkWin,
    checkGameStatus,
    prettyPrintBoard,
    flagCell,
    adjacentIndices,
  )
where

import Debug.Trace (trace)
import System.Random (randomRIO)

-- define the possible states for a cell
data CellState = Unopened | Opened | Flagged deriving (Eq, Show)

-- define single cell
data Cell = Cell
  { isMine :: Bool,
    state :: CellState,
    adjacentMines :: Int
  }
  deriving (Show)

-- board
type Board = [[Cell]]

-- statuses
data GameStatus = Ongoing | Won | Lost deriving (Eq, Show)

-- overall game state
data GameState = GameState
  { board :: Board,
    minesCount :: Int,
    gameStatus :: GameStatus
  }
  deriving (Show)

-- initialize empty board
initializeEmptyBoard :: Int -> Int -> Board
initializeEmptyBoard rows cols = replicate rows (replicate cols emptyCell)
  where
    emptyCell = Cell {isMine = False, state = Unopened, adjacentMines = 0} -- default cell

-- place the mines randomly on the board while also avoiding the first clicked cell
placeMines :: Int -> (Int, Int) -> Board -> IO Board
placeMines 0 _ board = return board -- the base case here is that theres no mines left to place
placeMines n (startRow, startCol) board = do
  let rows = length board
  let cols = length (head board)
  row <- randomRIO (0, rows - 1)
  col <- randomRIO (0, cols - 1)
  -- make sure the selected cell is not the first click and doesnt have mine
  if isMine (board !! row !! col) || (row == startRow && col == startCol)
    then placeMines n (startRow, startCol) board
    else placeMines (n - 1) (startRow, startCol) (placeMine row col board)

-- place single mine at the specified position
placeMine :: Int -> Int -> Board -> Board
placeMine row col board =
  [ [ if r == row && c == col
        then cell {isMine = True} -- mark cell as a mine
        else cell
      | (cell, c) <- zip rowCells [0 ..]
    ]
    | (rowCells, r) <- zip board [0 ..]
  ]

-- calculate number of adjacent mines for every cell
calculateAdjacency :: Board -> Board
calculateAdjacency board =
  [ [ cell {adjacentMines = countAdjacentMines r c board} -- update the cell with its adjacent mines count
      | (cell, c) <- zip rowCells [0 ..]
    ]
    | (rowCells, r) <- zip board [0 ..]
  ]

-- count the number of mines in the adjacent cells
countAdjacentMines :: Int -> Int -> Board -> Int
countAdjacentMines row col board =
  length
    [ () | (r, c) <- adjacentIndices row col board, isMine (board !! r !! c) -- count cells containing mines
    ]

-- get valid adjacent indices for a cell
adjacentIndices :: Int -> Int -> Board -> [(Int, Int)]
adjacentIndices row col board =
  [ (r, c)
    | r <- [row - 1 .. row + 1], -- keep in mind all neighbors in a 3x3 area
      c <- [col - 1 .. col + 1],
      r >= 0,
      c >= 0, -- make sure indexes are within bounds
      r < length board,
      c < length (head board),
      (r, c) /= (row, col) -- do not include the cell itself
  ]

-- open a cell and handle the behavior based on its state
openCell :: Int -> Int -> Board -> (Board, Maybe Bool)
openCell row col board
  | state cell == Opened || state cell == Flagged = (board, Nothing) -- skip already opened or flagged cells
  | isMine cell = (updateCell row col (\c -> c {state = Opened}) board, Just False) -- game over if mine is clicked
  | adjacentMines cell > 0 =
      (updateCell row col (\c -> c {state = Opened}) board, Just True) -- reveal numbered cell
  | otherwise = cascadeReveal board [(row, col)] -- cascade reveal for the connected zero cells
  where
    cell = board !! row !! col -- get the cell at position

-- cascade reveal for all adjacent zero cells
cascadeReveal :: Board -> [(Int, Int)] -> (Board, Maybe Bool)
cascadeReveal board [] = (board, Just True) -- no more
cascadeReveal board ((r, c) : queue)
  | state currentCell == Opened = cascadeReveal board queue -- skip already opened cells
  | adjacentMines currentCell > 0 =
      let newBoard = updateCell r c (\c -> c {state = Opened}) board
       in cascadeReveal newBoard queue -- reveal numbered cell and continue
  | otherwise =
      let newBoard = updateCell r c (\c -> c {state = Opened}) board
          neighbors = filter (\(nr, nc) -> state (newBoard !! nr !! nc) == Unopened) (adjacentIndices r c newBoard)
       in cascadeReveal newBoard (queue ++ neighbors) -- add unopened neighbors for the queue
  where
    currentCell = board !! r !! c -- get current cell

-- combine results of multiple actions
combineResults :: Maybe Bool -> Maybe Bool -> Maybe Bool
combineResults (Just False) _ = Just False
combineResults _ (Just False) = Just False
combineResults _ _ = Just True

-- update specific cell in the board
updateCell :: Int -> Int -> (Cell -> Cell) -> Board -> Board
updateCell row col f board =
  [ [ if r == row && c == col
        then f cell -- update function to the target cell
        else cell
      | (cell, c) <- zip rowCells [0 ..]
    ]
    | (rowCells, r) <- zip board [0 ..]
  ]

-- flag or unflag cell
flagCell :: Int -> Int -> Board -> Board
flagCell row col board = updateCell row col toggleFlag board
  where
    toggleFlag cell =
      case state cell of
        Unopened -> trace ("Flagging cell (" ++ show row ++ ", " ++ show col ++ ")") $ cell {state = Flagged}
        Flagged -> trace ("Unflagging cell (" ++ show row ++ ", " ++ show col ++ ")") $ cell {state = Unopened}
        _ -> trace ("Cannot flag an opened cell (" ++ show row ++ ", " ++ show col ++ ")") cell

-- checking game if won
checkWin :: Board -> Bool
checkWin board = all isCorrectlyHandled (concat board)
  where
    isCorrectlyHandled cell =
      (isMine cell && state cell == Flagged) || (not (isMine cell) && state cell == Opened)

-- function for debugging
prettyPrintBoard :: Board -> IO ()
prettyPrintBoard board = mapM_ (putStrLn . concatMap showCell) board
  where
    showCell cell = case state cell of
      Unopened -> "."
      Flagged -> "F"
      Opened -> if isMine cell then "*" else show (adjacentMines cell)

-- check current game status
checkGameStatus :: Board -> GameStatus
checkGameStatus board
  | any (\cell -> isMine cell && state cell == Opened) (concat board) = Lost -- game lost mine is opened
  | all isCorrectlyHandled (concat board) = Won -- game won if all mines are flagged and all other cells are opened
  | otherwise = Ongoing -- game still going
  where
    isCorrectlyHandled cell =
      (isMine cell && state cell == Flagged) || (not (isMine cell) && state cell == Opened)
