module Main where

import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck as QC
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import qualified Template

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests = testGroup "Tests" [unitTests, propertyTests]

unitTests :: TestTree
unitTests =
  testGroup
    "Unit tests"
    [ testCase "clampPaddle keeps value inside range" $ do
        Template.clampPaddle (-100) @?= minPaddle
        Template.clampPaddle 1000 @?= maxPaddle,
      testCase "singleplayer AI moves right paddle toward ball" $ do
        let stateUp =
              Template.initialState
                { Template.rightPaddle = 15,
                  Template.ballY = 10,
                  Template.ballVx = 1
                }
            movedUp = Template.stepGame Template.emptyInput stateUp
            stateDown =
              Template.initialState
                { Template.rightPaddle = 8,
                  Template.ballY = 14,
                  Template.ballVx = 1
                }
            movedDown = Template.stepGame Template.emptyInput stateDown
        Template.rightPaddle movedUp @?= 14
        Template.rightPaddle movedDown @?= 9,
      testCase "applyKey updates controls" $ do
        let w = Template.applyKey 'w' Template.emptyInput
            s = Template.applyKey 's' Template.emptyInput
            o = Template.applyKey 'o' Template.emptyInput
            l = Template.applyKey 'l' Template.emptyInput
            q = Template.applyKey 'q' Template.emptyInput
        Template.leftDelta w @?= (-1)
        Template.leftDelta s @?= 1
        Template.rightDelta o @?= (-1)
        Template.rightDelta l @?= 1
        Template.wantsQuit q @?= True,
      testCase "movePaddles applies clamped movement" $ do
        let state =
              Template.initialState
                { Template.leftPaddle = minPaddle,
                  Template.rightPaddle = maxPaddle
                }
            input = Template.Input (-10) 10 False
            moved = Template.movePaddles input state
        Template.leftPaddle moved @?= minPaddle
        Template.rightPaddle moved @?= maxPaddle,
      testCase "resetAfterScore awards right when left misses" $ do
        let state = Template.initialState {Template.leftScore = 2, Template.rightScore = 3}
            next = Template.resetAfterScore True state
        Template.leftScore next @?= 2
        Template.rightScore next @?= 4
        Template.ballX next @?= Template.boardWidth `div` 2
        Template.ballY next @?= Template.boardHeight `div` 2
        Template.frameCount next @?= 0,
      testCase "stepGame stops when quit requested" $ do
        let next = Template.stepGame (Template.Input 0 0 True) Template.initialState
        Template.isRunning next @?= False,
      testCase "realtime input does not advance frame or ball" $ do
        let state = Template.initialState
            next = Template.applyRealtimeInput (Template.Input (-1) 1 False) state
        Template.frameCount next @?= Template.frameCount state
        Template.ballX next @?= Template.ballX state
        Template.ballY next @?= Template.ballY state,
      testCase "chooseModel defaults to tinyllama" $ do
        Template.chooseModel Nothing @?= "tinyllama:latest"
        Template.chooseModel (Just "phi3:mini") @?= "phi3:mini",
      testCase "needsOllamaStart only on failure" $ do
        Template.needsOllamaStart ExitSuccess @?= False
        Template.needsOllamaStart (ExitFailure 1) @?= True
    ]

propertyTests :: TestTree
propertyTests =
  testGroup
    "Property tests"
    [ QC.testProperty "clampPaddle always returns valid range" $ \n ->
        let y = Template.clampPaddle n
         in y >= minPaddle && y <= maxPaddle,
      QC.testProperty "withinPaddle true at paddle center" $ \center0 ->
        let center = Template.clampPaddle center0
         in Template.withinPaddle center center,
      QC.testProperty "applyKey unknown key is identity" $ \c ->
        c `notElem` knownKeys QC.==>
          Template.applyKey c Template.emptyInput == Template.emptyInput,
      QC.testProperty "reboundY is bounded" $ \impact center ->
        let r = Template.reboundY impact center
         in r >= (-1) && r <= 1,
      QC.testProperty "moveBall keeps ball inside vertical playfield" $
        QC.forAll arbGameState $ \state0 ->
          let state = state0 {Template.ballY = clampBallY (Template.ballY state0)}
              moved = Template.moveBall state
           in Template.ballY moved >= 1 && Template.ballY moved <= Template.boardHeight - 2,
      QC.testProperty "stepGame increments frame count by one while running" $
        QC.forAll arbRunningState $ \state ->
          let next = Template.stepGame Template.emptyInput state
           in Template.frameCount next == Template.frameCount state + 1,
      QC.testProperty "stepGame keeps paddles in range" $
        QC.forAll arbRunningState $ \state ->
          let next = Template.stepGame (Template.Input 200 (-200) False) state
           in Template.leftPaddle next >= minPaddle
                && Template.leftPaddle next <= maxPaddle
                && Template.rightPaddle next >= minPaddle
                && Template.rightPaddle next <= maxPaddle
    ]

knownKeys :: [Char]
knownKeys = "wsoqlWSOQL"

minPaddle :: Int
minPaddle = 1 + Template.paddleSize `div` 2

maxPaddle :: Int
maxPaddle = Template.boardHeight - 2 - Template.paddleSize `div` 2

clampBallY :: Int -> Int
clampBallY y = max 1 (min (Template.boardHeight - 2) y)

arbGameState :: QC.Gen Template.GameState
arbGameState = do
  left <- QC.chooseInt (minPaddle, maxPaddle)
  right <- QC.chooseInt (minPaddle, maxPaddle)
  x <- QC.chooseInt (1, Template.boardWidth - 2)
  y <- QC.chooseInt (1, Template.boardHeight - 2)
  vx <- QC.elements [-1, 1]
  vy <- QC.elements [-1, 0, 1]
  ls <- QC.chooseInt (0, Template.maxScore)
  rs <- QC.chooseInt (0, Template.maxScore)
  fc <- QC.chooseInt (0, 10000)
  pure
    Template.GameState
      { Template.leftPaddle = left,
        Template.rightPaddle = right,
        Template.ballX = x,
        Template.ballY = y,
        Template.ballVx = vx,
        Template.ballVy = vy,
        Template.leftScore = ls,
        Template.rightScore = rs,
        Template.frameCount = fc,
        Template.chatDraft = "",
        Template.chatLog = [],
        Template.chatFocused = False,
        Template.isRunning = True
      }

arbRunningState :: QC.Gen Template.GameState
arbRunningState = do
  state <- arbGameState
  pure
    state
      { Template.leftScore = min (Template.maxScore - 1) (Template.leftScore state),
        Template.rightScore = min (Template.maxScore - 1) (Template.rightScore state),
        Template.isRunning = True
      }
