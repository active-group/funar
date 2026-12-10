{-# LANGUAGE InstanceSigs #-}
module Json where

import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)

data Json =
    Number Double
  | String String
  | Bool Bool
  | Null
  | Array [Json]
  | Object (Map String Json)
  deriving Show

data Error =
   Failure String Json
 | InObjectField String Error
 | InArray Integer Error
 deriving Show

-- decodeGameCommand :: Json -> Either Error GameCommand
-- decodeGameEvent :: Json -> Either Error GameEvent
data Decoder a = MkDecoder (Json -> Either Error a)

instance Functor Decoder where
  fmap :: (a -> b) -> Decoder a -> Decoder b
  fmap f (MkDecoder decode) =
    MkDecoder (\json -> fmap f (decode json))

instance Applicative Decoder where
  pure :: a -> Decoder a
  pure a = MkDecoder (\json -> Right a)
  (<*>) :: Decoder (a -> b) -> Decoder a -> Decoder b
  (<*>) (MkDecoder decodef) (MkDecoder decodea) =
    MkDecoder (\json ->
      case (decodef json, decodea json) of
        (Right f, Right a) -> Right (f a)
        (Left error, Right a) -> Left error
        (Right f, Left error) -> Left error
        (Left error1, Left error2) -> Left error1)

string :: Decoder String
string = MkDecoder (\json ->
          case json of
            String s -> Right s
            _ -> Left (Failure "not a string" json))

mapLeft :: (t -> a) -> Either t b -> Either a b
mapLeft f (Left a) = Left (f a)
mapLeft f (Right x) = Right x

-- erwartet Array von Json-Objekten: Jedes gleich dekodieren
list :: Decoder a -> Decoder [a]
list (MkDecoder decodeElement) =
  MkDecoder (\json ->
    case json of
      Array jsons -> 
        traverse (\(index, json) ->
                    mapLeft (InArray index) (decodeElement json))
                 (zip [0..] jsons)
      _ -> Left (Failure "not an array" json))
        