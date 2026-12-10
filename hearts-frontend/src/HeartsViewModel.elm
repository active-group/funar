module HeartsViewModel
  exposing (ViewModel, GameCommand(..), GameEvent(..), Player, PlayerName,
            Card, Hand, Pile, Trick, Rank(..), Suit(..), PlayerHands,
            emptyHand, emptyViewModel, deck, cardColor,
            viewModelProcessEvent,
            allSuits, allRanks,
            pileScore,
            recordCommands, getCommands)

import Dict exposing (Dict)

type Suit = Diamonds | Clubs | Spades | Hearts

-- |list of all suits
allSuits : List Suit
allSuits = [Spades, Hearts, Diamonds, Clubs]

type Rank = Two | Three | Four | Five | Six | Seven | Eight | Nine | Ten | Jack | Queen | King | Ace

-- |list of all ranks
allRanks : List Rank
allRanks = [Two, Three, Four, Five, Six, Seven, Eight, Nine, Ten,
            Jack, Queen, King, Ace]

-- |playing cards
type alias Card = { suit : Suit,
                    rank : Rank }

-- |full deck of all cards
deck : List Card
deck = List.concat (List.map (\ rank -> List.map (\ suit -> Card suit rank) allSuits) allRanks)

-- |during the game, a hand contains at least one card
type alias Hand = List Card

-- |remove a card from a hand
removeCard : Card -> Hand -> Hand
removeCard card hand = List.filter (\ card0 -> card /= card0) hand

-- |empty hand
emptyHand : Hand
emptyHand = []

cardColor : Card -> String
cardColor c =
    case c.suit of
        Spades -> "black"
        Clubs -> "black"
        Hearts -> "red"
        Diamonds -> "red"

type alias PlayerName = String
type alias Player = { name : PlayerName }

type alias Pile = List Card

type alias PlayerPiles = Dict PlayerName Pile
type alias PlayerHands  = Dict PlayerName Hand

type alias Trick = List (Player, Card)

emptyTrick : Trick
emptyTrick = []

type alias ViewModel =
  { players : List Player
  , hands : PlayerHands
  , piles : PlayerPiles
  , trick : Trick
  , winner : Maybe Player
  , gameCommands : List GameCommand
  }

emptyPlayerHands : PlayerHands
emptyPlayerHands = Dict.empty

emptyPlayerPiles : List Player -> PlayerPiles
emptyPlayerPiles players =
    Dict.fromList (List.map (\ player -> (player.name, [])) players)

emptyViewModel : List Player -> ViewModel
emptyViewModel players =
  { players = players
  , hands = emptyPlayerHands
  , piles = emptyPlayerPiles players
  , trick = emptyTrick
  , winner = Nothing
  , gameCommands = []
  }

type GameEvent =
    HandDealt Player Hand
  | PlayerTurnChanged Player
  | ValidCardPlayed Player Card
  | TrickTaken Player Trick
  | InvalidCardAttempted Player Card
  | GameEnded Player

type GameCommand =
    DealHands PlayerHands
  | PlayCard Player Card

viewModelProcessEvent : GameEvent -> ViewModel -> ViewModel
viewModelProcessEvent event viewModel =
  case event of
    HandDealt player hand ->
      { viewModel | hands = Dict.insert player.name hand viewModel.hands,
                trick = emptyTrick }
-- exercise: leave out cases
    PlayerTurnChanged player ->
      { viewModel | players = rotateTo player viewModel.players }
    ValidCardPlayed player card ->
      { viewModel | players = rotate (rotateTo player viewModel.players),
                hands = takeCard viewModel.hands player card,
                piles = viewModel.piles,
                trick = addToTrick player card viewModel.trick }
    TrickTaken player trick ->
      { viewModel | piles = addToPile viewModel.piles player (cardsOfTrick trick),
                trick = emptyTrick }
    InvalidCardAttempted _ _ -> viewModel
    GameEnded player ->
      { viewModel | winner = Just player }

-- |rotate assumes length of input > 0
rotate : List a -> List a
rotate l =
  case l of
    (x :: xs) -> xs ++ [x]
    [] -> Debug.todo "bug"

-- |rotateTo assumes target exists in input of length > 0
rotateTo : a -> List a -> List a
rotateTo y xs =
  case xs of
    x :: xsR -> if x == y
                then xs
                else rotateTo y (xsR ++ [x])
    [] -> Debug.todo "bug"

takeCard : PlayerHands -> Player -> Card -> PlayerHands
takeCard playerHand player card =
  Dict.update player.name (Maybe.map (removeCard card)) playerHand

addToTrick : Player -> Card -> Trick -> Trick
addToTrick player card trick = (player, card) :: trick

addToPile : PlayerPiles -> Player -> List Card -> PlayerPiles
addToPile playerPiles player cards =
  let updatePile m = Maybe.map (\ pile -> pile ++ cards) m
  in Dict.update player.name updatePile playerPiles

cardsOfTrick : Trick -> List Card
cardsOfTrick trick = List.map (\ (_, card) -> card) trick

cardScore : Card -> Int
cardScore card =
  case (card.suit, card.rank) of
   (Spades, Queen) -> 13
   (Hearts, _) -> 1
   _ -> 0

pileScore : Pile -> Int
pileScore pile = List.sum (List.map cardScore pile)

recordCommands : List GameCommand -> ViewModel -> ViewModel
recordCommands commands viewModel =
  { viewModel | gameCommands = viewModel.gameCommands ++ commands }

getCommands : ViewModel -> (List GameCommand, ViewModel)
getCommands viewModel =
  (viewModel.gameCommands, { viewModel | gameCommands = [] })