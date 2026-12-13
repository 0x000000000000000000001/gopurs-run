module Test.Main where

import Prelude

import Control.Monad.Rec.Class (tailRecM, Step(..))
import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_, oneOfMap)
import Data.Maybe (Maybe(..))
import Data.Monoid.Additive (Additive(..))
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Aff (launchAff_, makeAff, nonCanceler)
import Effect.Class as EC
import Effect.Console (logShow, log)
import Effect.Ref as Ref
import Run (AFF, EFFECT, Run, lift, liftAff, liftEffect, on, extract, runBaseAff, runBaseEffect, run, send)
import Run.Choose (CHOOSE, runChoose)
import Run.Except (EXCEPT, _except, catch, fail, note, runExcept, runExceptAt, runFail, throw, throwAt)
import Run.Reader (READER, ask, asks, local, runReader)
import Run.State (STATE, _state, evalState, execState, get, gets, modify, put, putAt, runState, runStateAt)
import Run.Writer (WRITER, censor, runWriter, tell)
import Test.Assert (assertEqual)
import Test.Examples as Examples
import Type.Proxy (Proxy(..))
import Type.Row (type (+))

data Talk a
  = Speak String a
  | Listen (String -> a)

derive instance functorTalk :: Functor Talk

type TALK r = (talk :: Talk | r)

_talk :: Proxy "talk"
_talk = Proxy

speak :: forall r. String -> Run (TALK + r) Unit
speak a = lift _talk $ Speak a unit

listen :: forall r. Run (TALK + r) String
listen = lift _talk $ Listen identity

---

program :: forall r. String -> Run (EXCEPT String + STATE String + r) Int
program a = do
  put "Hello"
  if a == "12" then put "World" $> 12
  else throw "Not 12"

program2 :: forall r. Run (STATE Int + EFFECT + r) Int
program2 = do
  for_ (Array.range 1 100000) \_ -> do
    modify (_ + 1)
  liftEffect $ log "Done"
  get

program3 :: forall r. Run (TALK + r) Unit
program3 = do
  speak "Hello, there."
  speak "What is your name?"
  name <- listen
  speak $ "Nice to meet you, " <> name <> "!"

program4 :: forall r. String -> Run (EXCEPT String + STATE String + r) Int
program4 a = do
  putAt _state "Hello"
  if a == "12" then putAt _state "World" $> 12
  else throwAt _except "Not 12"

type MyEffects =
  ( STATE Int
      + EXCEPT String
      + EFFECT
      + ()
  )

yesProgram :: Run MyEffects Unit
yesProgram = do
  whenM (gets (_ < 0)) do
    throw "Number is less than 0"
  whileM_ (gets (_ > 0)) do
    liftEffect $ log "Yes"
    modify (_ - 1)
  where
  whileM_
    :: forall a
     . Run MyEffects Boolean
    -> Run MyEffects a
    -> Run MyEffects Unit
  whileM_ mb ma = flip tailRecM unit \_ ->
    mb >>= if _ then ma $> Loop unit else pure $ Done unit

chooseProgram :: forall r. Run (CHOOSE + EFFECT + r) Int
chooseProgram = do
  n <- oneOfMap pure [ 1, 2, 3, 4, 5 ]
  liftEffect $ log $ show n
  pure (n + 1)

tcoLoop :: forall r. Int -> (Int -> Run r Unit) -> Run r Unit
tcoLoop n k = go n
  where
  go n'
    | n' == 0 = pure unit
    | otherwise = do
        k n'
        go (n' - 1)

stateTCO :: forall r. Run (STATE Int + r) Unit
stateTCO = tcoLoop 100000 put

writerTCO :: forall r. Run (WRITER (Additive Int) + r) Unit
writerTCO = tcoLoop 100000 \_ -> tell (Additive 1)

readerTCO :: forall r. Run (READER Unit + r) Unit
readerTCO = tcoLoop 100000 (const ask)

readerProgram :: forall r. Run (READER Int + r) Int
readerProgram = do
  a <- ask
  b <- asks (_ * 2)
  c <- local (_ + 10) ask
  pure (a + b + c)

writerProgram :: forall r. Run (WRITER String + r) Int
writerProgram = do
  tell "a"
  censor (_ <> "!") do
    tell "b"
    tell "c"
  pure 42

failProgram :: forall r. Boolean -> Run (EXCEPT Unit + r) Int
failProgram ok =
  if ok then note unit (Just 7)
  else fail

timeoutRun :: Run (AFF + ()) Boolean
timeoutRun = do
  fired <- liftAff $ makeAff \cb -> do
    flag <- Ref.new false
    Examples.setTimeout 15 do
      Ref.write true flag
      done <- Ref.read flag
      cb (Right done)
    pure nonCanceler
  pure fired

main :: Effect Unit
main = do
  let r1 = program "42" # runState "" # runExcept # extract
  logShow r1
  assertEqual { actual: r1, expected: Left "Not 12" }

  let r2 = program "42" # runExcept # runState "" # extract
  logShow r2
  assertEqual { actual: r2, expected: Tuple "Hello" (Left "Not 12") }

  let r3 = program "12" # runState "" # runExcept # extract
  logShow r3
  assertEqual { actual: r3, expected: Right (Tuple "World" 12) }

  res1 <- program2 # runState 0 # runBaseEffect
  logShow res1
  assertEqual { actual: res1, expected: Tuple 100000 100000 }

  spokenRef <- Ref.new ([] :: Array String)
  let
    runSpeak = send # on _talk case _ of
      Speak str a -> do
        liftEffect do
          log str
          Ref.modify_ (_ <> [ str ]) spokenRef
        pure a
      Listen reply -> pure $ reply "Gerald"

  program3
    # run runSpeak
    # runBaseEffect
  spoken <- Ref.read spokenRef
  assertEqual
    { actual: spoken
    , expected:
        [ "Hello, there."
        , "What is your name?"
        , "Nice to meet you, Gerald!"
        ]
    }

  let r4a = program4 "42" # runStateAt _state "" # runExceptAt _except # extract
  logShow r4a
  assertEqual { actual: r4a, expected: Left "Not 12" }

  let r4b = program4 "42" # runExceptAt _except # runStateAt _state "" # extract
  logShow r4b
  assertEqual { actual: r4b, expected: Tuple "Hello" (Left "Not 12") }

  let r4c = program4 "12" # runStateAt _state "" # runExceptAt _except # extract
  logShow r4c
  assertEqual { actual: r4c, expected: Right (Tuple "World" 12) }

  Tuple finalYes _ <- yesProgram
    # catch (liftEffect <<< log)
    # runState 10
    # runBaseEffect
  assertEqual { actual: finalYes, expected: 0 }

  as <- chooseProgram
    # runChoose
    # runBaseEffect
  logShow (as :: Array Int)
  assertEqual { actual: as, expected: [ 2, 3, 4, 5, 6 ] }

  assertEqual { actual: readerProgram # runReader 5 # extract, expected: 30 }
  assertEqual { actual: writerProgram # runWriter # extract, expected: Tuple "ab!c!" 42 }
  assertEqual { actual: failProgram true # runFail # extract, expected: Just 7 }
  assertEqual { actual: failProgram false # runFail # extract, expected: Nothing }
  assertEqual { actual: (modify (_ + 3) *> get) # evalState 4 # extract, expected: 7 }
  assertEqual { actual: (modify (_ + 3) *> pure "ok") # execState 4 # extract, expected: 7 }

  assertEqual { actual: stateTCO # runState 0 # extract, expected: Tuple 1 unit }
  assertEqual { actual: writerTCO # runWriter # extract, expected: Tuple (Additive 100000) unit }
  assertEqual { actual: readerTCO # runReader unit # extract, expected: unit }

  exRes <- Examples.main
  logShow exRes
  assertEqual { actual: exRes, expected: Tuple 10 unit }

  Examples.mainSleep

  launchAff_ do
    fired <- runBaseAff timeoutRun
    EC.liftEffect do
      assertEqual { actual: fired, expected: true }
      log "setTimeout callback verified"
