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
    chooseModel,
    needsOllamaStart,
    main,
    applyKey,
    applyRealtimeInput,
    stepGame,
    movePaddles,
    moveBall,
    reboundY,
    resetAfterScore,
    withinPaddle,
    clampPaddle
  )
where

import Brick
  ( BrickEvent (..),
    EventM,
    Widget,
    attrName,
    neverShowCursor,
    padLeftRight,
    str,
    withAttr,
    (<=>)
  )
import qualified Brick
import Brick.Main (App (..), customMain, halt)
import Brick.BChan (newBChan, writeBChan)
import Brick.Util (fg)
import Brick.Widgets.Border (border)
import Brick.Widgets.Center (center)
import Control.Concurrent (forkIO, threadDelay)
import Control.Monad (forever, void)
import Control.Monad.State.Class (get, put)
import Data.Char (toLower)
import Data.List (isInfixOf)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (ExitSuccess))
import System.Process
  ( StdStream (NoStream),
    createProcess,
    proc,
    readProcessWithExitCode,
    std_err,
    std_in,
    std_out
  )
import qualified Graphics.Vty as V
import qualified Graphics.Vty.CrossPlatform as VCross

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
    chatDraft :: String,
    chatLog :: [String],
    chatFocused :: !Bool,
    isRunning :: !Bool
  }
  deriving (Eq, Show)

data Input = Input
  { leftDelta :: !Int,
    rightDelta :: !Int,
    wantsQuit :: !Bool
  }
  deriving (Eq, Show)

data Tick = Tick

data Name = Board
  deriving (Eq, Ord, Show)

boardWidth :: Int
boardWidth = 70

boardHeight :: Int
boardHeight = 24

aiName :: String
aiName = "Mope-9000"

paddleSize :: Int
paddleSize = 4

maxScore :: Int
maxScore = 7

frameMicros :: Int
frameMicros = 33_333

ballMoveEveryNFrames :: Int
ballMoveEveryNFrames = 3

chatLogLimit :: Int
chatLogLimit = 40

chatVisibleLines :: Int
chatVisibleLines = 6

singlePlayer :: Bool
singlePlayer = True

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
      chatDraft = "",
      chatLog = [aiName <> ": i am Mope-9000. tab to chat with me."],
      chatFocused = False,
      isRunning = True
    }

emptyInput :: Input
emptyInput = Input 0 0 False

main :: IO ()
main = do
  ensureOllamaReady
  chan <- newBChan 16
  void . forkIO . forever $ do
    threadDelay frameMicros
    writeBChan chan Tick
  let buildVty = VCross.mkVty V.defaultConfig
  initialVty <- buildVty
  void $ customMain initialVty buildVty (Just chan) app initialState

app :: App GameState Tick Name
app =
  App
    { appDraw = drawUI,
      appChooseCursor = neverShowCursor,
      appHandleEvent = handleEvent,
      appStartEvent = pure (),
      appAttrMap = const theMap
    }

drawUI :: GameState -> [Widget Name]
drawUI state =
  [ center $ border $ ui
  ]
  where
    ui =
      str "Terminal Pong (Brick)" <=>
      str ("Singleplayer vs " <> aiName <> ": W/S move, Tab chat, Q quit") <=>
      str ("Score " <> show (leftScore state) <> " : " <> show (rightScore state) <> " (first to " <> show maxScore <> ")") <=>
      str "" <=>
      boardWidget state <=>
      str "" <=>
      withAttr (attrName "ai") (str (aiName <> " (AI Opponent)")) <=>
      padLeftRight 2 (portraitWidget state) <=>
      str "" <=>
      chatWidget state <=>
      endLine
    endLine
      | isRunning state = str ""
      | otherwise = withAttr (attrName "gameover") (str "Game over. Press Q to exit.")

boardWidget :: GameState -> Widget Name
boardWidget state =
  withAttr (attrName "board") $
    foldr (<=>) (str "") (map str (renderBoard state))

portraitWidget :: GameState -> Widget Name
portraitWidget state =
  foldr (<=>) (str "") (map str (aiPortrait state))

chatWidget :: GameState -> Widget Name
chatWidget state =
  withAttr (attrName "chat") $
    str ("Chat " <> focusLabel) <=>
    foldr (<=>) (str "") (map str recentLines) <=>
    str draftLine
  where
    focusLabel
      | chatFocused state = "(active, Enter sends)"
      | otherwise = "(Tab to focus)"
    recentLines = takeLast chatVisibleLines (chatLog state)
    cursor
      | chatFocused state = "_"
      | otherwise = ""
    draftLine = "> " <> chatDraft state <> cursor

aiPortrait :: GameState -> [String]
aiPortrait state
  | aiLost =
      [ "   .-''''-.   ",
        "  /  .--.  \\  ",
        " |  ( T  T) | ",
        " |   . -- . | ",
        " |  / ____\\ | ",
        "  \\  \\____/ /  ",
        "   '.__..__.'   ",
        "   i am sad :(  "
      ]
  | aiWon =
      [ "   .-''''-.   ",
        "  /  .--.  \\  ",
        " |  ( ^  ^) | ",
        " |   .____. | ",
        " |  /_----_\\| ",
        "  \\  \\__/  /  ",
        "   '.__..__.'   ",
        "   i won! :D   "
      ]
  | otherwise =
      [ "   .-''''-.   ",
        "  /  .--.  \\  ",
        " |  ( o  o) | ",
        " |    .--.  | ",
        " |  \\_====/ | ",
        "  \\  '---' /  ",
        "   '.__..__.'   ",
        "   AI READY >:) "
      ]
  where
    aiLost = not (isRunning state) && leftScore state > rightScore state
    aiWon = not (isRunning state) && rightScore state > leftScore state

handleEvent :: BrickEvent Name Tick -> EventM Name GameState ()
handleEvent event = do
  state <- get
  case event of
    VtyEvent (V.EvKey (V.KChar '\t') []) ->
      put state {chatFocused = not (chatFocused state)}
    VtyEvent (V.EvKey V.KEnter []) ->
      if chatFocused state
        then do
          next <- Brick.suspendAndResume' (sendChatMessageIO state)
          put next
        else pure ()
    VtyEvent (V.EvKey V.KBS []) ->
      if chatFocused state
        then put state {chatDraft = dropLast (chatDraft state)}
        else pure ()
    VtyEvent (V.EvKey V.KDel []) ->
      if chatFocused state
        then put state {chatDraft = dropLast (chatDraft state)}
        else pure ()
    AppEvent Tick ->
      if isRunning state
        then put (stepGame emptyInput state)
        else pure ()
    VtyEvent (V.EvKey (V.KChar c) []) ->
      if chatFocused state
        then put state {chatDraft = chatDraft state <> [c]}
        else
          let input = applyKey c emptyInput
              next = applyRealtimeInput input state
           in if wantsQuit input then halt else put next
    VtyEvent (V.EvKey V.KEsc []) -> halt
    _ -> pure ()

theMap :: Brick.AttrMap
theMap =
  Brick.attrMap
    V.defAttr
    [ (attrName "board", fg V.white),
      (attrName "ai", fg V.brightCyan),
      (attrName "chat", fg V.green),
      (attrName "gameover", fg V.red)
    ]

sendChatMessageIO :: GameState -> IO GameState
sendChatMessageIO state
  | null msg = pure state
  | otherwise = do
      reply <- ollamaReply msg state
      pure
        state
          { chatDraft = "",
            chatLog = takeLast chatLogLimit (chatLog state ++ ["You: " <> msg, aiName <> ": " <> reply])
          }
  where
    msg = trim (chatDraft state)

ensureOllamaReady :: IO ()
ensureOllamaReady = do
  envModel <- lookupEnv "OLLAMA_MODEL"
  let model = chooseModel envModel
  (status, _, _) <- readProcessWithExitCode "ollama" ["ps"] ""
  if needsOllamaStart status
    then startOllamaServer
    else pure ()
  void . forkIO $ do
    _ <- readProcessWithExitCode "ollama" ["pull", model] ""
    pure ()

startOllamaServer :: IO ()
startOllamaServer = do
  _ <- createProcess (proc "ollama" ["serve"]) {std_in = NoStream, std_out = NoStream, std_err = NoStream}
  pure ()

chooseModel :: Maybe String -> String
chooseModel envModel = maybe "tinyllama:latest" id envModel

needsOllamaStart :: ExitCode -> Bool
needsOllamaStart status = status /= ExitSuccess

ollamaReply :: String -> GameState -> IO String
ollamaReply msg state = do
  envModel <- lookupEnv "OLLAMA_MODEL"
  let model = chooseModel envModel
      prompt =
        unlines
          [ "You are " <> aiName <> ", an AI pong opponent in a terminal game.",
            "Be concise (max 2 short sentences), playful, and in lowercase.",
            "Current score human: " <> show (leftScore state) <> ", ai: " <> show (rightScore state) <> ".",
            "Player message: " <> msg
          ]
  (code, out, err) <- readProcessWithExitCode "ollama" ["run", model, prompt] ""
  pure $ case code of
    ExitSuccess ->
      let cleaned = trim (headLine out)
       in if null cleaned then fallbackReply msg state else cleaned
    _ ->
      let lowerErr = map toLower err
       in if "could not connect" `isInfixOf` lowerErr || "connection refused" `isInfixOf` lowerErr
            then "ollama is offline. start it with: ollama serve"
            else fallbackReply msg state

headLine :: String -> String
headLine = takeWhile (/= '\n')

fallbackReply :: String -> GameState -> String
fallbackReply raw state
  | "hello" `isInfixOf` msg || "hi" `isInfixOf` msg = "hello human. please miss the ball."
  | "name" `isInfixOf` msg = "i am " <> aiName <> ", the paddle philosopher."
  | "sad" `isInfixOf` msg = "i get sad when you win, yes."
  | "easy" `isInfixOf` msg = "i can pretend to be easy, but not today."
  | "gg" `isInfixOf` msg = "gg. i respect your wrists."
  | "score" `isInfixOf` msg = "score is " <> show (leftScore state) <> " to " <> show (rightScore state)
  | otherwise = "focus on the ball. i am watching your paddle."
  where
    msg = map toLower raw

trim :: String -> String
trim = dropWhile (== ' ') . reverse . dropWhile (== ' ') . reverse

dropLast :: String -> String
dropLast [] = []
dropLast xs = init xs

takeLast :: Int -> [a] -> [a]
takeLast n xs = drop (length xs - n') xs
  where
    n' = max 0 n

applyKey :: Char -> Input -> Input
applyKey c input =
  case toLower c of
    'w' -> input {leftDelta = leftDelta input - 1}
    's' -> input {leftDelta = leftDelta input + 1}
    'o' -> input {rightDelta = rightDelta input - 1}
    'l' -> input {rightDelta = rightDelta input + 1}
    'q' -> input {wantsQuit = True}
    _ -> input

applyRealtimeInput :: Input -> GameState -> GameState
applyRealtimeInput input state
  | wantsQuit input = state {isRunning = False}
  | otherwise = movePaddles input state

stepGame :: Input -> GameState -> GameState
stepGame input state
  | wantsQuit effectiveInput = state {isRunning = False}
  | leftScore moved >= maxScore = moved {isRunning = False}
  | rightScore moved >= maxScore = moved {isRunning = False}
  | otherwise = moved
  where
    effectiveInput
      | singlePlayer = input {rightDelta = aiRightDelta state}
      | otherwise = input
    moved = maybeMoveBall (movePaddles effectiveInput state)

aiRightDelta :: GameState -> Int
aiRightDelta state
  | targetY < rightPaddle state = -1
  | targetY > rightPaddle state = 1
  | otherwise = 0
  where
    targetY
      | ballVx state > 0 = ballY state
      | otherwise = boardHeight `div` 2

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
