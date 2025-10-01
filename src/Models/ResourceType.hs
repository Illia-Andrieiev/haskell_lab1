{-# LANGUAGE OverloadedStrings #-}

module Models.ResourceType where

import qualified Database.MySQL.Base as MySQL
import Database.Persistable
import Data.Text (pack, unpack)
import Data.Maybe (fromMaybe)

data ResourceType = ResourceType
  { rtId   :: Maybe Int
  , rtName :: String
  } deriving (Show, Eq)

maybeInt :: MySQL.MySQLValue -> Maybe Int
maybeInt (MySQL.MySQLInt32 i) = Just (fromIntegral i)
maybeInt (MySQL.MySQLInt64 i) = Just (fromIntegral i)
maybeInt _ = Nothing

maybeText :: MySQL.MySQLValue -> Maybe String
maybeText (MySQL.MySQLText t) = Just (unpack t)
maybeText _ = Nothing

parseResourceType :: [MySQL.MySQLValue] -> ResourceType
parseResourceType [i, n] = ResourceType (maybeInt i) (fromMaybe "" (maybeText n))
parseResourceType _ = error "parseResourceType: unexpected row shape"

instance Persistable ResourceType where
  tableName _ = "resource_types"
  toColumns (ResourceType _ name) =
    [ ("name", MySQL.MySQLText (pack name)) ]
