{-# LANGUAGE OverloadedStrings #-}

module Models.UsageStat where

import qualified Database.MySQL.Base as MySQL
import Database.Persistable
import Data.Text (pack, unpack)
import Data.Maybe (fromMaybe)

data UsageStat = UsageStat
  { usageId      :: Maybe Int
  , usageResId   :: Maybe Int
  , usageUserId  :: Maybe Int
  , usageLastAccess :: Maybe String  -- DATETIME stored as text
  , usageCount   :: Maybe Int
  } deriving (Show, Eq)

maybeInt :: MySQL.MySQLValue -> Maybe Int
maybeInt (MySQL.MySQLInt32 i) = Just (fromIntegral i)
maybeInt (MySQL.MySQLInt64 i) = Just (fromIntegral i)
maybeInt _ = Nothing

maybeText :: MySQL.MySQLValue -> Maybe String
maybeText (MySQL.MySQLText t) = Just (unpack t)
maybeText _ = Nothing

parseUsage :: [MySQL.MySQLValue] -> UsageStat
parseUsage [i, rid, uid, lastAcc, cnt] =
  UsageStat (maybeInt i) (maybeInt rid) (maybeInt uid) (maybeText lastAcc) (maybeInt cnt)
parseUsage _ = error "parseUsage: unexpected row shape"

instance Persistable UsageStat where
  tableName _ = "usage_stats"
  toColumns (UsageStat _ rid uid lastAcc cnt) =
    [ ("resource_id", maybe MySQL.MySQLNull (MySQL.MySQLInt32 . fromIntegral) rid)
    , ("user_id", maybe MySQL.MySQLNull (MySQL.MySQLInt32 . fromIntegral) uid)
    , ("last_access", maybe MySQL.MySQLNull (MySQL.MySQLText . pack) lastAcc)
    , ("access_count", maybe MySQL.MySQLNull (MySQL.MySQLInt32 . fromIntegral) cnt)
    ]
