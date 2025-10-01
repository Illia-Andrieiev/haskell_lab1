{-# LANGUAGE OverloadedStrings #-}

module Models.Address where

import qualified Database.MySQL.Base as MySQL
import Database.Persistable
import Data.Text (pack, unpack)
import Data.Maybe (fromMaybe)

data Address = Address
  { addressId     :: Maybe Int
  , addrResourceId :: Maybe Int
  , addrUrl       :: Maybe String
  } deriving (Show, Eq)

maybeInt :: MySQL.MySQLValue -> Maybe Int
maybeInt (MySQL.MySQLInt32 i) = Just (fromIntegral i)
maybeInt (MySQL.MySQLInt64 i) = Just (fromIntegral i)
maybeInt _ = Nothing

maybeText :: MySQL.MySQLValue -> Maybe String
maybeText (MySQL.MySQLText t) = Just (unpack t)
maybeText _ = Nothing

parseAddress :: [MySQL.MySQLValue] -> Address
parseAddress [i, rid, url] = Address (maybeInt i) (maybeInt rid) (maybeText url)
parseAddress _ = error "parseAddress: unexpected row shape"

instance Persistable Address where
  tableName _ = "addresses"
  toColumns (Address _ rid url) =
    [ ("resource_id", maybe MySQL.MySQLNull (MySQL.MySQLInt32 . fromIntegral) rid)
    , ("url", maybe MySQL.MySQLNull (MySQL.MySQLText . pack) url)
    ]
