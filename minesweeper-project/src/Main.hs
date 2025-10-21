module Main where

import Control.Monad (void, when)
import qualified Data.Function as Function (on)
import Data.IORef (IORef, modifyIORef, newIORef, readIORef, writeIORef)
import Data.List (minimumBy) -- this import is for finding least risky move
import qualified Graphics.UI.Threepenny as UI
import Graphics.UI.Threepenny.Core
import Minesweeper

-- these functions are for cell states
isFlagged :: Cell -> Bool
isFlagged cell = state cell == Flagged -- true is the cell is flagged

isUnopened :: Cell -> Bool
isUnopened cell = state cell == Unopened -- true is cell is not revealed

-- finding all adjacent cell for the current cell position
adjacentCells :: Int -> Int -> Board -> [Cell]
adjacentCells row col board =
  [ board !! r !! c
    | r <- [max 0 (row - 1) .. min (length board - 1) (row + 1)], -- rows
      c <- [max 0 (col - 1) .. min (length (head board) - 1) (col + 1)], -- columns
      (r, c) /= (row, col) -- do not include the selected cell
  ]

main :: IO ()
main = startGUI defaultConfig setup

setup :: Window -> UI ()
setup window = do
  addCSS -- add css style for the UI
  return window # set title "Minesweeper"

  -- initialization
  let board = initializeEmptyBoard 9 9 -- 9x9 board
  boardWithMines <- liftIO $ placeMines 10 (0, 0) board -- 10 mines and they are going to placed randomly
  let finalBoard = calculateAdjacency boardWithMines
  boardRef <- liftIO $ newIORef finalBoard -- store board in mutable reference
  flagModeRef <- liftIO $ newIORef False -- game in flag mode
  gameOverRef <- liftIO $ newIORef False -- game over

  -- the UI elemetns
  container <- UI.div #. "container"
  statusMessage <- UI.div #. "status" # set text "Game in Progress"
  flagButton <- mkFlagButton flagModeRef
  resetButton <- mkResetButton window boardRef flagModeRef gameOverRef container statusMessage
  revealButton <- mkRevealButton window boardRef flagModeRef gameOverRef container statusMessage
  revealAllCellsButton <- mkRevealAllCellsButton window boardRef flagModeRef gameOverRef container statusMessage

  -- UI elements in the window
  getBody window #+ [element statusMessage, element flagButton, element resetButton, element revealButton, element revealAllCellsButton, element container]

  -- render
  refreshGrid window boardRef flagModeRef gameOverRef container statusMessage

-- flag mode button
mkFlagButton :: IORef Bool -> UI Element
mkFlagButton flagModeRef = do
  btn <- UI.button #. "flag-button" # set text "Flag Mode: Off"
  on UI.click btn $ \_ -> do
    liftIO $ modifyIORef flagModeRef not -- toggling the flag mode
    isFlagMode <- liftIO $ readIORef flagModeRef
    void $ element btn # set text ("Flag Mode: " ++ if isFlagMode then "On" else "Off")
  return btn

-- button for revealing all cells and this is just a feature I added for debugging
mkRevealAllCellsButton :: Window -> IORef Board -> IORef Bool -> IORef Bool -> Element -> Element -> UI Element
mkRevealAllCellsButton window boardRef flagModeRef gameOverRef container statusMessage = do
  btn <- UI.button #. "reveal-all-cells-button" # set text "Reveal All Cells"
  on UI.click btn $ \_ -> do
    revealAllCells window boardRef
    refreshGrid window boardRef flagModeRef gameOverRef container statusMessage -- updating the UI
  return btn

-- function for revealing all cells
revealAllCells :: Window -> IORef Board -> UI ()
revealAllCells window boardRef = do
  board <- liftIO $ readIORef boardRef
  let revealedBoard = map (map revealCell) board -- opening all the cells
  liftIO $ writeIORef boardRef revealedBoard
  mapM_ (uncurry $ refreshCell window boardRef) [(r, c) | r <- [0 .. length board - 1], c <- [0 .. length (head board) - 1]] -- refreshing all the cells
  where
    revealCell cell = cell {state = Opened}

-- button for resetting the game
mkResetButton :: Window -> IORef Board -> IORef Bool -> IORef Bool -> Element -> Element -> UI Element
mkResetButton window boardRef flagModeRef gameOverRef container statusMessage = do
  btn <- UI.button #. "reset-button" # set text "Reset Game"
  on UI.click btn $ \_ -> do
    newBoard <- liftIO $ do
      let board = initializeEmptyBoard 9 9
      boardWithMines <- placeMines 10 (0, 0) board
      return $ calculateAdjacency boardWithMines
    liftIO $ writeIORef boardRef newBoard -- reset board
    liftIO $ writeIORef gameOverRef False -- reset game status
    liftIO $ writeIORef flagModeRef False -- reset flagging
    void $ element statusMessage # set text "Game in Progress" -- reset status message
    refreshGrid window boardRef flagModeRef gameOverRef container statusMessage -- reset UI
  return btn

-- creating the rows of the board
mkRow :: Window -> IORef Board -> IORef Bool -> IORef Bool -> Element -> Element -> ([Cell], Int) -> UI Element
mkRow window boardRef flagModeRef gameOverRef container statusMessage (row, r) = do
  -- mapping each cells in the row to a UI element
  cells <- mapM (mkCell window boardRef flagModeRef gameOverRef container statusMessage r) (zip row [0 ..])
  UI.div #. "row" #+ map return cells -- combine

-- create the grid by mapping rows to UI elemetns
mkGrid :: Window -> IORef Board -> IORef Bool -> IORef Bool -> Element -> Element -> UI Element
mkGrid window boardRef flagModeRef gameOverRef container statusMessage = do
  board <- liftIO $ readIORef boardRef
  rows <- mapM (mkRow window boardRef flagModeRef gameOverRef container statusMessage) (zip board [0 ..])
  UI.div #. "grid" #+ map return rows -- combine

-- create individual cell
mkCell :: Window -> IORef Board -> IORef Bool -> IORef Bool -> Element -> Element -> Int -> (Cell, Int) -> UI Element
mkCell window boardRef flagModeRef gameOverRef container statusMessage row (cell, col) = do
  let cellIdStr = cellId row col -- unique id for cell
  let cellClass = case state cell of -- find the cell class depending on its state
        Unopened -> "cell unopened"
        Flagged -> "cell flagged"
        Opened -> if isMine cell then "cell mine" else "cell opened"
  btn <- UI.div #. cellClass # set UI.id_ cellIdStr # set text (cellDisplay cell) -- creating the cell element
  on UI.click btn $ \_ -> do
    gameOver <- liftIO $ readIORef gameOverRef -- checking game status
    if gameOver
      then return () -- ignore clicks when game is over
      else do
        board <- liftIO $ readIORef boardRef -- get the current board state
        isFlagMode <- liftIO $ readIORef flagModeRef -- check if flag mode is active
        let (newBoard, result) =
              if isFlagMode
                then (toggleFlag row col board, Nothing) -- change flag if in flag mode
                else openCell row col board -- else open cell
        liftIO $ writeIORef boardRef newBoard -- update
        case result of
          Just False -> do
            -- end game when mine is hit
            liftIO $ writeIORef gameOverRef True
            void $ element statusMessage # set text "Game Over"
            revealAllMines window boardRef
          Just True -> do
            -- refresh the grid when cell is opened
            refreshGrid window boardRef flagModeRef gameOverRef container statusMessage
            -- check game status
            when (allNonMineCellsOpened newBoard) $ do
              liftIO $ writeIORef gameOverRef True
              void $ element statusMessage # set text "You Win!"
          Nothing -> refreshGrid window boardRef flagModeRef gameOverRef container statusMessage
  return btn

-- refreshing grid UI
refreshGrid :: Window -> IORef Board -> IORef Bool -> IORef Bool -> Element -> Element -> UI ()
refreshGrid window boardRef flagModeRef gameOverRef container statusMessage = do
  void $ element container # set children [] -- clean exisiting grid
  newGrid <- mkGrid window boardRef flagModeRef gameOverRef container statusMessage -- create new grid
  void $ element container # set children [newGrid] -- add new grid in container

-- css style
addCSS :: UI ()
addCSS = do
  let css =
        unlines
          [ "body { font-family: Arial, sans-serif; }",
            ".cell { width: 40px; height: 40px; display: inline-block; border: 1px solid #ccc; text-align: center; line-height: 40px; }",
            ".cell.unopened { background-color: #ddd; cursor: pointer; }",
            ".cell.opened { background-color: #fff; }",
            ".cell.mine { background-color: red; }",
            ".cell.flagged { background-color: blue; color: white; }",
            ".container { display: flex; justify-content: center; align-items: center; flex-wrap: wrap; width: fit-content; margin: 20px auto; }",
            ".status { margin-bottom: 10px; font-size: 20px; text-align: center; }",
            ".flag-button, .reset-button, .reveal-button { margin: 5px; padding: 10px 15px; font-size: 16px; }"
          ]
  UI.runFunction $
    ffi
      ( "var style = document.createElement('style');"
          ++ "style.innerHTML = %1;"
          ++ "document.head.appendChild(style);"
      )
      css

-- get text representation of the game
cellDisplay :: Cell -> String
cellDisplay cell = case state cell of
  Unopened -> "." -- not opened cells
  Flagged -> "F" -- flagged cells
  Opened -> if isMine cell then "*" else show (adjacentMines cell) -- mines

-- check if all non mines are revealed
allNonMineCellsOpened :: Board -> Bool
allNonMineCellsOpened board =
  all (\cell -> isMine cell || state cell == Opened) (concat board)

-- toggle flag state
toggleFlag :: Int -> Int -> Board -> Board
toggleFlag row col board =
  let toggle cell =
        if state cell == Flagged
          then cell {state = Unopened} -- remove flag
          else
            if state cell == Unopened
              then cell {state = Flagged} -- add flag
              else cell -- no change
   in map
        ( \(rIdx, row') ->
            if rIdx == row
              then map (\(cIdx, cell) -> if cIdx == col then toggle cell else cell) (zip [0 ..] row')
              else row'
        )
        (zip [0 ..] board)

-- generate unique id for cell
cellId :: Int -> Int -> String
cellId row col = "cell-" ++ show row ++ "-" ++ show col

-- function for revealing all mines in the board
revealAllMines :: Window -> IORef Board -> UI ()
revealAllMines window boardRef = do
  board <- liftIO $ readIORef boardRef
  let cells = concatMap (\(r, row) -> map (\(c, cell) -> (r, c, cell)) (zip [0 ..] row)) (zip [0 ..] board)
  mapM_ revealMine cells
  where
    revealMine (row, col, cell)
      | isMine cell = refreshCell window boardRef row col -- reveal only if mine
      | otherwise = return ()

-- function to refresh single cell
refreshCell :: Window -> IORef Board -> Int -> Int -> UI ()
refreshCell window boardRef row col = do
  board <- liftIO $ readIORef boardRef -- get the current board state
  let cell = (board !! row) !! col -- get specific cell
  let cellText = cellDisplay cell -- get display text for the cell
  mCellButton <- getElementById window (cellId row col) -- find corresponding UI element
  case mCellButton of
    Just cellButton -> void $ element cellButton # set text cellText -- update UI element
    Nothing -> return () -- element not found

-- button for play move
mkRevealButton :: Window -> IORef Board -> IORef Bool -> IORef Bool -> Element -> Element -> UI Element
mkRevealButton window boardRef flagModeRef gameOverRef container statusMessage = do
  btn <- UI.button #. "reveal-button" # set text "Play Move"
  on UI.click btn $ \_ -> do
    gameOver <- liftIO $ readIORef gameOverRef -- checking if the game is over
    if gameOver
      then return () -- game over then do nothing
      else do
        board <- liftIO $ readIORef boardRef -- board state
        let move = findSafeMove board <|> Just (findLeastRiskyMove board) -- next move
        case move of
          Just (row, col) -> do
            let (newBoard, result) = openCell row col board
            liftIO $ writeIORef boardRef newBoard -- update board
            case result of
              Just False -> do
                -- when hit a mine then game over
                liftIO $ writeIORef gameOverRef True
                void $ element statusMessage # set text "Game Over"
                revealAllMines window boardRef
              Just True -> do
                -- made a safe move
                refreshGrid window boardRef flagModeRef gameOverRef container statusMessage
                when (allNonMineCellsOpened newBoard) $ do
                  liftIO $ writeIORef gameOverRef True
                  void $ element statusMessage # set text "You Win!"
              Nothing -> return ()
          Nothing -> return () -- no more moves
  return btn

-- find a safe move for phase 2
findSafeMove :: Board -> Maybe (Int, Int)
findSafeMove board = do
  -- generate the list of all cell coordinates on the board
  let coords = [(r, c) | r <- [0 .. length board - 1], c <- [0 .. length (head board) - 1]]
  -- filtering the coordinates with safe cells
  let safeCells = filter isSafe coords
  -- when theres no safe cells then return nothing else return safe cell
  if null safeCells then Nothing else Just (head safeCells)
  where
    isSafe (row, col) =
      let cell = (board !! row) !! col -- get cell at coordinate
       in not (isMine cell) -- make sure cell is not mine
            && state cell == Unopened -- the has to be unopened
            -- make sure number of the flagged neighbours are the same number for adjacent mines
            && adjacentMines cell == length (filter isFlagged (adjacentCells row col board))
            -- at least one neighbouring cell is unopened
            && any isUnopened (adjacentCells row col board)

-- finding the least risky move basing off probability
findLeastRiskyMove :: Board -> (Int, Int)
findLeastRiskyMove board =
  -- generate the list of all cell coordinates on the board
  let coords = [(r, c) | r <- [0 .. length board - 1], c <- [0 .. length (head board) - 1]]
      -- calculate risk for unopened cell
      risks = [(coord, riskValue coord) | coord <- coords, isUnopenedCell coord]
   in -- select cell with minimum risk value
      fst $ minimumBy (compare `Function.on` snd) risks
  where
    -- check if cell is unopened and also not a mine
    isUnopenedCell (row, col) =
      let cell = (board !! row) !! col
       in state cell == Unopened && not (isMine cell)
    -- calculate risk value for the cell
    riskValue (row, col) =
      let neighbors = adjacentCells row col board -- get neighbour cells
          totalFlags = length (filter isFlagged neighbors) -- count flagged neighbours
          totalUnopened = length (filter isUnopened neighbors) -- count unopened neighbors
       in -- if there are no unopened neighbours then we have to assume maximum risk else then calculate risk as flagged to unopened ratio
          if totalUnopened == 0 then 1.0 else fromIntegral totalFlags / fromIntegral totalUnopened
