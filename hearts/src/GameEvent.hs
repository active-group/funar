{-# LANGUAGE InstanceSigs #-}

module GameEvent where

import Cards
import Data.Map (Map)
import qualified Data.Map as Map

-- Event:
-- - Objekt, das ein Ereignis repräsentiert
-- - ... liegt in der Vergangenheit, Fakt
-- - fachlich
-- - kein Zustand

-- Event Sourcing:
-- - Events enthalten alle relevante Information über Ereignis
-- - jedes Ereignis führt zu Event
-- - => Events bestandführende System
-- - Redundanz OK

{-
data GameEvent =
    PlayerEnteredRoom Player
  | CardsShuffled Hand Hand Hand Hand
  | CardPlayed Player Card
  | TrickMade Player Trick
  | GameStarted [Player] -- Reihenfolge am Tisch
  | GameEnded Player -- Gewinner:in
  | PlayerTurnChanged Player

-- Command:
-- - Wunsch, daß etwas passiert (in der Zukunft)

data GameCommand =
    PlayCard Player Card
-}

data GameEvent
  = HandDealt Player Hand
  | PlayerTurnChanged Player
  | ValidCardPlayed Player Card
  | TrickTaken Player Trick
  | InvalidCardAttempted Player Card
  | GameEnded Player
  deriving (Show, Eq)

data GameCommand
  = DealHands (Map Player Hand)
  | PlayCard Player Card
  deriving (Show, Eq)

-- Monade für den Spielablauf / Spielregeln
data Game a
  = RecordEvent GameEvent (() -> Game a)
  | GetCommand (GameCommand -> Game a)
  | IsCardValid Player Card (Bool -> Game a)
  | IsTurnComplete (Maybe (Player, Trick) -> Game a)
  | IsGameEnded (Maybe Player -> Game a)
  | GetNextPlayer Player (Player -> Game a)
  | Return a

recordEventM :: GameEvent -> Game ()
recordEventM event = RecordEvent event Return

isCardValidM :: Player -> Card -> Game Bool
isCardValidM player card = IsCardValid player card Return

isTurnCompleteM :: Game (Maybe (Player, Trick))
isTurnCompleteM = IsTurnComplete Return

getWinnerIfGameEnded :: Game (Maybe Player)
getWinnerIfGameEnded = IsGameEnded Return

getNextPlayer :: Player -> Game Player
getNextPlayer player = GetNextPlayer player Return

instance Functor Game

instance Applicative Game

instance Monad Game where
  return :: a -> Game a
  return = Return
  (>>=) :: Game a -> (a -> Game b) -> Game b
  (>>=) (RecordEvent event cont) next =
    RecordEvent event (\x -> cont x >>= next)
  (>>=) (IsCardValid player card cont) next =
    IsCardValid player card (\x -> cont x >>= next) 
  (>>=) (IsTurnComplete cont) next =
    IsTurnComplete (\x -> cont x >>= next)
  (>>=) (IsGameEnded cont) next =
    IsGameEnded (\x -> cont x >>= next)
  (>>=) (GetNextPlayer player cont) next =
    GetNextPlayer player (\x -> cont x >>= next)
  (>>=) (Return result) next = next result

-- Ereignisse eines Befehls ermitteln
-- Just winner: Spiel vorbei
tableProcessCommandM :: GameCommand -> Game (Maybe Player) --
tableProcessCommandM (DealHands hands) =
  let pairs = Map.toList hands
      -- events = map (uncurry HandDealt) pairs
      -- records = map recordEventM events
      records = map (recordEventM . uncurry HandDealt) pairs
   in do
        sequence_ records
        return Nothing -- Spiel ist noch nicht vorbei
tableProcessCommandM (PlayCard player card) =
  do
    valid <- isCardValidM player card
    if valid
      then do
        recordEventM (ValidCardPlayed player card)
        -- ist letzter Zug in der Runde?
        isTurnComplete <- isTurnCompleteM
        -- - wenn ja, dann
        case isTurnComplete of
          --   - wenn nein, dann:
          --     - event: PlayerTurnChanged
          Nothing ->
            do
              nextPlayer <- getNextPlayer player
              recordEventM (PlayerTurnChanged nextPlayer)
              return Nothing
          Just (trickWinner, trick) ->
            --   - event TrickTaken
            do
              recordEventM (TrickTaken trickWinner trick)
              winner <- getWinnerIfGameEnded
              case winner of
                Nothing ->
                  do
                    recordEventM (PlayerTurnChanged trickWinner)
                    return Nothing
                Just gameWinner ->
                  do
                    recordEventM (GameEnded gameWinner)
                    return (Just gameWinner)
      else do
        recordEventM (InvalidCardAttempted player card)
        return Nothing

-- Gesamtes Spiel bis zum Gewinner
tableLoopM :: GameCommand -> Game Player
tableLoopM command =
    do maybeWinner <- tableProcessCommandM command
       case maybeWinner of
        Nothing -> GetCommand tableLoopM
        Just winner -> return winner