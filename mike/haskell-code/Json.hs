module Json where

data Json =
    Number Double
  | String String
  | Bool Bool
  | Null
  | Array [Json]
  | Object (Map String Json)