module Template
  ( GameState (..),
    Input (..),
    initialState,
    emptyInput,
    boardWidth,
    boardHeight,
    paddleSize,
    maxScore,
    ballMoveEveryNFrames,
    main,
    applyKey,
    stepGame,
    movePaddles,
    moveBall,
    reboundY,
    resetAfterScore,
    withinPaddle,
    clampPaddle
  )
where

import Control.Exception (finally)
import Control.Monad (unless, when)
import Data.Char (toLower)
import System.IO
  ( BufferMode (NoBuffering),
    Handle,
    hFlush,
    hGetBuffering,
    hGetEcho,
    hReady,
    hSetBuffering,
    hSetEcho,
    stdin,
    stdout
  )
import Control.Concurrent (threadDelay)

data GameState = GameState
  { leftPaddle :: !Int,
    rightPaddle :: !Int,
    ballX :: !Int,
    ballY :: !Int,
    ballVx :: !Int,
    ballVy :: !Int,
    leftScore :: !Int,
    rightScore :: !Int,
    frameCount :: !Int,
    isRunning :: !Bool
  }
  deriving (Eq, Show)

data Input = Input
  { leftDelta :: !Int,
    rightDelta :: !Int,
    wantsQuit :: !Bool
  }
  deriving (Eq, Show)

data TerminalState = TerminalState
  { oldInBufferMode :: !BufferMode,
    oldOutBufferMode :: !BufferMode,
    oldEchoMode :: !Bool
  }

boardWidth :: Int
boardWidth = 70

boardHeight :: Int
boardHeight = 24

paddleSize :: Int
paddleSize = 4

maxScore :: Int
maxScore = 7

frameMicros :: Int
frameMicros = 33_333

ballMoveEveryNFrames :: Int
ballMoveEveryNFrames = 3

leftPaddleX :: Int
leftPaddleX = 2

rightPaddleX :: Int
rightPaddleX = boardWidth - 3

initialState :: GameState
initialState =
  GameState
    { leftPaddle = boardHeight `div` 2,
      rightPaddle = boardHeight `div` 2,
      ballX = boardWidth `div` 2,
      ballY = boardHeight `div` 2,
      ballVx = -1,
      ballVy = 1,
      leftScore = 0,
      rightScore = 0,
      frameCount = 0,
      isRunning = True
    }

emptyInput :: Input
emptyInput = Input 0 0 False

main :: IO ()
main = do
  terminal <- setupTerminal
  putStr "\ESC[2J\ESC[?25l"
  hFlush stdout
  gameLoop initialState `finally` teardownTerminal terminal

setupTerminal :: IO TerminalState
setupTerminal = do
  inBuffer <- hGetBuffering stdin
  outBuffer <- hGetBuffering stdout
  echoMode <- hGetEcho stdin
  hSetBuffering stdin NoBuffering
  hSetBuffering stdout NoBuffering
  hSetEcho stdin False
  pure (TerminalState inBuffer outBuffer echoMode)

teardownTerminal :: TerminalState -> IO ()
teardownTerminal terminal = do
  hSetBuffering stdin (oldInBufferMode terminal)
  hSetBuffering stdout (oldOutBufferMode terminal)
  hSetEcho stdin (oldEchoMode terminal)
  putStr "\ESC[?25h\ESC[0m\n"
  hFlush stdout

gameLoop :: GameState -> IO ()
gameLoop state = do
  render state
  if isRunning state
    then do
      input <- gatherInput stdin emptyInput
      let next = stepGame input state
      threadDelay frameMicros
      gameLoop next
    else waitForQuit

waitForQuit :: IO ()
waitForQuit = do
  ready <- hReady stdin
  if ready
    then do
      c <- getChar
      unless (toLower c == 'q') waitForQuit
    else do
      threadDelay frameMicros
      waitForQuit

gatherInput :: Handle -> Input -> IO Input
gatherInput handle acc = do
  ready <- hReady handle
  if ready
    then do
      c <- getChar
      gatherInput handle (applyKey c acc)
    else pure acc

applyKey :: Char -> Input -> Input
applyKey c input =
  case toLower c of
    'w' -> input {leftDelta = leftDelta input - 1}
    's' -> input {leftDelta = leftDelta input + 1}
    'o' -> input {rightDelta = rightDelta input - 1}
    'l' -> input {rightDelta = rightDelta input + 1}
    'q' -> input {wantsQuit = True}
    _ -> input

stepGame :: Input -> GameState -> GameState
stepGame input state
  | wantsQuit input = state {isRunning = False}
  | leftScore moved >= maxScore = moved {isRunning = False}
  | rightScore moved >= maxScore = moved {isRunning = False}
  | otherwise = moved
  where
    moved = maybeMoveBall (movePaddles input state)

maybeMoveBall :: GameState -> GameState
maybeMoveBall state
  | nextFrame `mod` ballMoveEveryNFrames == 0 =
      (moveBall state) {frameCount = nextFrame}
  | otherwise = state {frameCount = nextFrame}
  where
    nextFrame = frameCount state + 1

movePaddles :: Input -> GameState -> GameState
movePaddles input state =
  state
    { leftPaddle = clampPaddle (leftPaddle state + leftDelta input),
      rightPaddle = clampPaddle (rightPaddle state + rightDelta input)
    }

moveBall :: GameState -> GameState
moveBall state
  | nextX <= 0 = resetAfterScore True state
  | nextX >= boardWidth - 1 = resetAfterScore False state
  | otherwise =
      state
        { ballX = collidedX,
          ballY = collidedY,
          ballVx = nextVx,
          ballVy = nextVy
        }
  where
    rawX = ballX state + ballVx state
    rawY = ballY state + ballVy state
    bouncedVy
      | rawY <= 1 = 1
      | rawY >= boardHeight - 2 = -1
      | otherwise = ballVy state
    bouncedY
      | rawY <= 1 = 1
      | rawY >= boardHeight - 2 = boardHeight - 2
      | otherwise = rawY
    hitLeft = rawX == leftPaddleX + 1 && withinPaddle bouncedY (leftPaddle state)
    hitRight = rawX == rightPaddleX - 1 && withinPaddle bouncedY (rightPaddle state)
    nextVx
      | hitLeft = 1
      | hitRight = -1
      | otherwise = ballVx state
    nextVy
      | hitLeft = reboundY bouncedY (leftPaddle state)
      | hitRight = reboundY bouncedY (rightPaddle state)
      | otherwise = bouncedVy
    collidedX
      | hitLeft = leftPaddleX + 1
      | hitRight = rightPaddleX - 1
      | otherwise = rawX
    collidedY = bouncedY
    nextX = collidedX

reboundY :: Int -> Int -> Int
reboundY impactY paddleCenter
  | impactY < paddleCenter = -1
  | impactY > paddleCenter = 1
  | otherwise = 0

resetAfterScore :: Bool -> GameState -> GameState
resetAfterScore leftMissed state =
  state
    { leftScore = leftScore state + if leftMissed then 0 else 1,
      rightScore = rightScore state + if leftMissed then 1 else 0,
      ballX = boardWidth `div` 2,
      ballY = boardHeight `div` 2,
      ballVx = if leftMissed then 1 else -1,
      ballVy = if even (leftScore state + rightScore state) then 1 else -1,
      frameCount = 0
    }

withinPaddle :: Int -> Int -> Bool
withinPaddle y paddleCenter =
  y >= paddleCenter - paddleSize `div` 2
    && y <= paddleCenter + paddleSize `div` 2

clampPaddle :: Int -> Int
clampPaddle y = max minY (min maxY y)
  where
    minY = 1 + paddleSize `div` 2
    maxY = boardHeight - 2 - paddleSize `div` 2

render :: GameState -> IO ()
render state = do
  putStr "\ESC[H"
  putStrLn "Terminal Pong  |  Left: W/S   Right: O/L   Quit: Q"
  putStrLn ("Score  " <> show (leftScore state) <> " : " <> show (rightScore state) <> "  (first to " <> show maxScore <> ")")
  mapM_ putStrLn (renderBoard state)
  when (not (isRunning state)) $
    putStrLn "Game over. Press Q to exit."
  hFlush stdout

renderBoard :: GameState -> [String]
renderBoard state =
  [ [tileAt state x y | x <- [0 .. boardWidth - 1]]
    | y <- [0 .. boardHeight - 1]
  ]

tileAt :: GameState -> Int -> Int -> Char
tileAt state x y
  | isBorder = '#'
  | x == leftPaddleX && withinPaddle y (leftPaddle state) = '|'
  | x == rightPaddleX && withinPaddle y (rightPaddle state) = '|'
  | x == boardWidth `div` 2 && y > 0 && y < boardHeight - 1 && odd y = ':'
  | x == ballX state && y == ballY state = 'O'
  | otherwise = ' '
  where
    isBorder = x == 0 || x == boardWidth - 1 || y == 0 || y == boardHeight - 1
