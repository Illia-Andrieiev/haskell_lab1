{-# LANGUAGE OverloadedStrings #-}

module Models.Author where

import qualified Database.MySQL.Base as MySQL
import Database.Persistable
import Data.Text (pack, unpack)
import Data.Maybe (fromMaybe)

data Author = Author
  { authorId       :: Maybe Int    -- id INT AUTO_INCREMENT PRIMARY KEY
  , authorName     :: String       -- name VARCHAR(255) NOT NULL
  , authorAffil    :: Maybe String -- affiliation VARCHAR(255)
  } deriving (Show, Eq)

-- helpers (local)
maybeInt :: MySQL.MySQLValue -> Maybe Int
maybeInt (MySQL.MySQLInt32 i) = Just (fromIntegral i)
maybeInt (MySQL.MySQLInt64 i) = Just (fromIntegral i)
maybeInt _ = Nothing

maybeText :: MySQL.MySQLValue -> Maybe String
maybeText (MySQL.MySQLText t) = Just (unpack t)
maybeText _ = Nothing

-- parse row coming from query (id, name, affiliation)
parseAuthor :: [MySQL.MySQLValue] -> Author
parseAuthor [i, n, a] =
  Author (maybeInt i) (fromMaybe "" (maybeText n)) (maybeText a)
parseAuthor _ = error "parseAuthor: unexpected row shape"

instance Persistable Author where
  tableName _ = "authors"
  toColumns (Author _ name aff) =
    [ ("name", MySQL.MySQLText (pack name))
    , ("affiliation", maybe MySQL.MySQLNull (MySQL.MySQLText . pack) aff)
    ]
