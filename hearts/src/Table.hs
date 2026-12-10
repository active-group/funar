module Table(TableState, emptyTableState,
             runTable)
where

import qualified Data.Foldable as Foldable

import qualified Data.Set as Set
import Data.Set (Set)

import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map, (!))

import Cards
import GameEvent

import Debug.Trace (trace)

-- | Wert einer Karte
cardScore :: Card -> Integer
cardScore (Card Spades Queen) = 13
cardScore (Card Hearts _) = 1
cardScore _ = 0

-- * Spiellogik

-- Hände der Spieler
type PlayerHands = Map Player Hand

-- eingezogene Karten, pro Spieler
type PlayerPiles = Map Player Pile

data TableState =
  TableState
  { tableStatePlayers :: [Player],
    tableStateCurrentPlayer :: Player,
    tableStateHands   :: PlayerHands,
    tableStatePiles  :: PlayerPiles,
    tableStateTrick   :: Trick
  }
  deriving Show

-- Anfangszustand herstellen
emptyTableState :: [Player] -> TableState
emptyTableState players =
  TableState {
    tableStatePlayers = players,
    tableStateCurrentPlayer = head players, -- temporary
    tableStateHands = Map.fromList (map (\ player -> (player, emptyHand)) players),
    tableStatePiles = Map.fromList (map (\ player -> (player, emptyPile)) players),
    tableStateTrick = emptyTrick
  }

-- $setup
-- >>> let mike = Player "Mike"
-- >>> let nicole = Player "Nicole"
-- >>> let peter = Player "Peter"
-- >>> let annette = Player "Annette"
-- >>> let players = [mike, nicole, peter, annette]
-- >>> let state0 = emptyTableState players

-- | ist das Spiel noch am Anfang?
-- >>> gameAtBeginning state0
-- True
gameAtBeginning :: TableState -> Bool
gameAtBeginning tableState =
  (trickEmpty (tableStateTrick tableState)) && 
    (all pileEmpty (Map.elems (tableStatePiles tableState)))

-- | wer ist als nächstes dran?
-- >>> playerAfter state0 mike
-- Player {playerName = "Nicole"}
-- >>> playerAfter state0 nicole
-- Player {playerName = "Peter"}
-- >>> playerAfter state0 peter
-- Player {playerName = "Annette"}
-- >>> playerAfter state0 annette
-- Player {playerName = "Mike"}
playerAfter :: TableState -> Player -> Player
playerAfter state player =
  let players = tableStatePlayers state
  in case dropWhile (/= player) players of
       _this:next:_ -> next
       [] -> error "unknown player"
       [_] -> head players

-- | wer ist gerade dran?
-- >>> currentPlayer state0
-- Player {playerName = "Mike"}
currentPlayer :: TableState -> Player
currentPlayer state =
  tableStateCurrentPlayer state

-- | ist es zulässig, diese Karte auszuspielen?
-- >>> playValid state0 mike (Card Clubs Two)
-- False
playValid :: TableState -> Player -> Card -> Bool
playValid tableState player card =
  let hand = tableStateHands tableState ! player
      trick = tableStateTrick tableState
  in
  containsCard card hand &&
  (trickEmpty trick ||
   (let firstCard = leadingCardOfTrick trick
        firstSuit = suit firstCard
    in  suit card == firstSuit -- ok if suit is followed
        || all (\card -> suit card /= firstSuit) (handCards hand))) && -- ok if no such suit in hand
  if gameAtBeginning tableState
  then card ==  Card Clubs Two
  else currentPlayer tableState == player

-- | ist diese Runde vorbei?
-- >>> roundOver state0
-- False
roundOver :: TableState -> Bool
roundOver state =
  length (tableStatePlayers state) == length (trickToList (tableStateTrick state))

-- | wer muß den Stich einziehen?
-- >>> whoTakesTrick emptyTrick
-- Nothing
-- >>> let trick1 = addToTrick mike (Card Clubs Two) emptyTrick
-- >>> let trick2 = addToTrick nicole (Card Clubs Ten) trick1
-- >>> let trick3 = addToTrick peter (Card Diamonds Two) trick2
-- >>> let trick4 = addToTrick annette (Card Clubs Five) trick3
-- >>> whoTakesTrick trick4
-- Just (Player {playerName = "Nicole"})

whoTakesTrick :: Trick -> Maybe Player
whoTakesTrick trick =
  case reverse (trickToList trick) of 
    [] -> Nothing
    pairs@((_, Card { suit = leadingSuit } ) : rest') ->
      let isMatch (p, card) = suit card == leadingSuit
          matches = filter isMatch pairs
          cmp (_, card1) (_, card2) = compare (rank card1) (rank card2)
          (player, _) = Foldable.maximumBy cmp matches
      in Just player
  
-- | Falls Runde vorbei, Stich und Aufnehmer:in liefern
roundOverTrick :: TableState -> Maybe (Trick, Player)
roundOverTrick state =
  if roundOver state
  then
    let trick = tableStateTrick state
    in fmap (\player -> (trick, player)) (whoTakesTrick trick)
  else Nothing

-- | Wert eines Stapels
-- >>> let trick1 = addToTrick mike (Card Clubs Two) emptyTrick
-- >>> let trick2 = addToTrick nicole (Card Clubs Ten) trick1
-- >>> let trick3 = addToTrick peter (Card Hearts Two) trick2
-- >>> let trick4 = addToTrick annette (Card Spades Queen) trick3
-- >>> pileScore (pileAddTrick emptyPile trick4)
-- 14
pileScore :: Pile -> Integer
pileScore pile = sum (map cardScore (pileCards pile))

-- | Ist das Spiel vorbei und wenn ja wer hat gewonnen?
gameOver :: TableState -> Maybe Player
gameOver state =
  if all isHandEmpty (Map.elems (tableStateHands state))
  then 
    let playerScores = Map.toList (fmap pileScore (tableStatePiles state))
        cmp (_, score1) (_, score2) = compare score1 score2
    in Just (fst (Foldable.minimumBy cmp playerScores))
  else 
    Nothing

-- | Karte ausspielen
playCard :: PlayerHands -> Player -> Card -> PlayerHands
playCard playerHands player card =
  Map.alter (fmap (removeCard card)) player playerHands

-- | Karten zum Stapel hinzufügen
addTrickToPile :: PlayerPiles -> Player -> Trick -> PlayerPiles
addTrickToPile playerPiles player trick =
  let playerPile = Map.findWithDefault emptyPile player playerPiles
  in Map.insert player (pileAddTrick playerPile trick) playerPiles

dealHand :: Player -> Hand -> PlayerHands -> PlayerHands
dealHand player hand hands = Map.insert player hand hands

-- Ein Event verarbeiten, Auswirkung auf TableState
processEvent :: GameEvent -> TableState -> TableState
processEvent (HandDealt player hand) state =
  state {
    tableStateHands = dealHand player hand (tableStateHands state)
  }
processEvent (PlayerTurnChanged player) state =
  state {
    tableStateCurrentPlayer = player
  }
processEvent (ValidCardPlayed player card) state =
  state {
    tableStateHands = playCard (tableStateHands state) player card,
    tableStateTrick = addToTrick player card (tableStateTrick state)
  }

processEvent (TrickTaken player trick) state = 
  state {
    tableStateTrick = emptyTrick,
    tableStatePiles = addTrickToPile (tableStatePiles state) player trick
  }
processEvent (InvalidCardAttempted player card) state = state
processEvent (GameEnded player) state = state

-- Konvention: Erfolg/fertig = Right, Mißerfolg/noch nicht fertig = Left
-- data Either l r = Left l | Right r

--                                 ^^^^^^^^^^^ Akkumulator umgekehrte Reihenfolge
runTable :: Game a -> (TableState, [GameEvent]) -> 
   (Either (GameCommand -> Game a) a, 
   TableState,
   [GameEvent])
runTable (RecordEvent event cont) (state, revents) =
  let newState = processEvent event state
  in runTable (cont ()) (newState, event:revents)
runTable (GetCommand cont) (state, revents) = (Left cont, state, reverse revents)
runTable (IsCardValid player card cont) (state, revents) =
  runTable (cont (playValid state player card)) (state, revents)
runTable (IsTurnComplete cont) (state, revents) =
  runTable (cont (fmap swapTuple (roundOverTrick state))) (state, revents)
runTable (IsGameEnded cont) (state, revents) =
  runTable (cont (gameOver state)) (state, revents)
runTable (GetNextPlayer player cont) (state, revents) =
  runTable (cont (playerAfter state player)) (state, revents)
runTable (Return result) (state, revents) = (Right result, state, reverse revents)

swapTuple (a, b) = (b, a)