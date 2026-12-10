{-# LANGUAGE InstanceSigs #-}
module GameEvent where

import Cards

import qualified Data.Map as Map
import Data.Map (Map)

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
data Game a =
     RecordEvent GameEvent (() -> Game a)
   | IsCardValid Player Card (Bool -> Game a)
   | RoundOverTrick (Maybe (Trick, Player) -> Game a)
   | PlayerAfter Player (Player -> Game a)
   | GameOver (Maybe Player -> Game a)
   | Return a

recordEventM :: GameEvent -> Game ()
recordEventM event = RecordEvent event Return

isCardValidM :: Player -> Card -> Game Bool
isCardValidM player card = IsCardValid player card Return

roundOverTrickM :: Game (Maybe (Trick, Player))
roundOverTrickM = RoundOverTrick Return

playerAfterM :: Player -> Game Player
playerAfterM player = PlayerAfter player Return

gameOverM :: Game (Maybe Player)
gameOverM = GameOver Return

instance Functor Game where

instance Applicative Game where

instance Monad Game where
    return :: a -> Game a
    return = Return
    (>>=) :: Game a -> (a -> Game b) -> Game b
    (>>=) (RecordEvent event cont) next =
        RecordEvent event (\x -> cont x >>= next)
    (>>=) (IsCardValid player card cont) next =
        IsCardValid player card (\x -> cont x >>= next)
    (>>=) (RoundOverTrick cont) next =
        RoundOverTrick ( \over -> cont over >>= next)
    (>>=) (PlayerAfter player cont) next =
        PlayerAfter player (\player -> cont player >>= next)
    (>>=) (GameOver cont) next =
        GameOver ( \won -> cont won >>= next)
    (>>=) (Return result) next = next result

-- Ereignisse eines Befehls ermitteln
-- Just winner: Spiel vorbei
tableProcessCommandM :: GameCommand -> Game (Maybe Player) --
tableProcessCommandM (DealHands hands) =
    let pairs = Map.toList hands
        -- events = map (uncurry HandDealt) pairs
        -- records = map recordEventM events
        records = map (recordEventM . uncurry HandDealt) pairs
    in do sequence_ records
          return Nothing -- Spiel ist noch nicht vorbei
tableProcessCommandM (PlayCard player card) =
    do valid <- isCardValidM player card
       if valid
       then
        do recordEventM (ValidCardPlayed player card)
           roundOverTrick <- roundOverTrickM
           case roundOverTrick of
              Just (trick, trickTaker) ->
                do recordEventM (TrickTaken trickTaker trick)
                   over <- gameOverM
                   case over of
                     Just winner ->
                       do recordEventM (GameEnded winner)
                          return (Just winner)
                     Nothing ->
                       do recordEventM (PlayerTurnChanged trickTaker)
                          return Nothing
              Nothing ->
                do nextPlayer <- playerAfterM player
                   recordEventM (PlayerTurnChanged nextPlayer)
                   return Nothing

       else 
        do recordEventM (InvalidCardAttempted player card)
           return Nothing
