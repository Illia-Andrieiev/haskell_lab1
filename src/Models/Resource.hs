{-# LANGUAGE OverloadedStrings #-}

module Models.Resource where

import qualified Database.MySQL.Base as MySQL
import Database.Persistable
import Data.Text (pack, unpack)
import Data.Maybe (fromMaybe)

data Resource = Resource
  { resourceId        :: Maybe Int
  , resourceTitle     :: String        -- title NOT NULL in schema
  , resourceAuthorId  :: Maybe Int
  , resourceAnnot     :: Maybe String
  , resourceTypeId    :: Maybe Int
  , resourcePurpose   :: Maybe String
  , resourceOpenDate  :: Maybe String  -- DATE stored as text representation
  , resourceUsageTerm :: Maybe Int
  , resourceConditions :: Maybe String
  } deriving (Show, Eq)

maybeInt :: MySQL.MySQLValue -> Maybe Int
maybeInt (MySQL.MySQLInt32 i) = Just (fromIntegral i)
maybeInt (MySQL.MySQLInt64 i) = Just (fromIntegral i)
maybeInt _ = Nothing

maybeText :: MySQL.MySQLValue -> Maybe String
maybeText (MySQL.MySQLText t) = Just (unpack t)
maybeText _ = Nothing

parseResource :: [MySQL.MySQLValue] -> Resource
parseResource [rid, title, aid, ann, tid, pu, od, ut, uc] =
  Resource
    (maybeInt rid)
    (fromMaybe "" (maybeText title))
    (maybeInt aid)
    (maybeText ann)
    (maybeInt tid)
    (maybeText pu)
    (maybeText od)
    (maybeInt ut)
    (maybeText uc)
parseResource _ = error "parseResource: unexpected row shape"

instance Persistable Resource where
  tableName _ = "resources"
  toColumns (Resource _ title a ann ty pu od ut uc) =
    [ ("title", MySQL.MySQLText (pack title))
    , ("author_id", maybe MySQL.MySQLNull (MySQL.MySQLInt32 . fromIntegral) a)
    , ("annotation", maybe MySQL.MySQLNull (MySQL.MySQLText . pack) ann)
    , ("type_id", maybe MySQL.MySQLNull (MySQL.MySQLInt32 . fromIntegral) ty)
    , ("purpose", maybe MySQL.MySQLNull (MySQL.MySQLText . pack) pu)
    , ("open_date", maybe MySQL.MySQLNull (MySQL.MySQLText . pack) od)
    , ("usage_term", maybe MySQL.MySQLNull (MySQL.MySQLInt32 . fromIntegral) ut)
    , ("usage_conditions", maybe MySQL.MySQLNull (MySQL.MySQLText . pack) uc)
    ]
