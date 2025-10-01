{-# LANGUAGE OverloadedStrings #-}

module Models.ResourceTag where

import qualified Database.MySQL.Base as MySQL
import Database.Persistable

data ResourceTag = ResourceTag
  { rtResourceId :: Int
  , rtTagId      :: Int
  } deriving (Show, Eq)

instance Persistable ResourceTag where
  tableName _ = "resource_tags"
  toColumns (ResourceTag rid tid) =
    [ ("resource_id", MySQL.MySQLInt32 (fromIntegral rid))
    , ("tag_id", MySQL.MySQLInt32 (fromIntegral tid))
    ]
