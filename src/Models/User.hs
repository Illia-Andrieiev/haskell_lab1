{-# LANGUAGE OverloadedStrings #-}

module Models.User where

import qualified Database.MySQL.Base as MySQL
import Database.Persistable
import Data.Text (pack, unpack)
import Data.Maybe (fromMaybe)

data User = User
  { userId    :: Maybe Int
  , username  :: String
  , email     :: String
  } deriving (Show, Eq)

maybeInt :: MySQL.MySQLValue -> Maybe Int
maybeInt (MySQL.MySQLInt32 i) = Just (fromIntegral i)
maybeInt (MySQL.MySQLInt64 i) = Just (fromIntegral i)
maybeInt _ = Nothing

maybeText :: MySQL.MySQLValue -> Maybe String
maybeText (MySQL.MySQLText t) = Just (unpack t)
maybeText _ = Nothing

parseUser :: [MySQL.MySQLValue] -> User
parseUser [i, u, e] = User (maybeInt i) (fromMaybe "" (maybeText u)) (fromMaybe "" (maybeText e))
parseUser _ = error "parseUser: unexpected row shape"

instance Persistable User where
  tableName _ = "users"
  toColumns (User _ uname mail) =
    [ ("username", MySQL.MySQLText (pack uname))
    , ("email", MySQL.MySQLText (pack mail))
    ]
