{-# LANGUAGE OverloadedStrings #-}

module Models.Tag where

import qualified Database.MySQL.Base as MySQL
import Database.Persistable
import Data.Text (pack, unpack)
import Data.Maybe (fromMaybe)

data Tag = Tag
  { tagId   :: Maybe Int
  , tagName :: Maybe String
  } deriving (Show, Eq)

maybeInt :: MySQL.MySQLValue -> Maybe Int
maybeInt (MySQL.MySQLInt32 i) = Just (fromIntegral i)
maybeInt (MySQL.MySQLInt64 i) = Just (fromIntegral i)
maybeInt _ = Nothing

maybeText :: MySQL.MySQLValue -> Maybe String
maybeText (MySQL.MySQLText t) = Just (unpack t)
maybeText _ = Nothing

parseTag :: [MySQL.MySQLValue] -> Tag
parseTag [i, n] = Tag (maybeInt i) (maybeText n)
parseTag _ = error "parseTag: unexpected row shape"

instance Persistable Tag where
  tableName _ = "tags"
  toColumns (Tag _ name) =
    [ ("name", maybe MySQL.MySQLNull (MySQL.MySQLText . pack) name) ]
