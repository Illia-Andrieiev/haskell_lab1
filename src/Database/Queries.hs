{-# LANGUAGE OverloadedStrings #-}

module Database.Queries
  ( -- Authors
    getAuthors
  , addAuthor
  , updateAuthor
  , deleteAuthor
    -- Users
  , getUsers
  , addUser
  , updateUser
  , deleteUser
    -- Resource types
  , getResourceTypes
  , addResourceType
  , updateResourceType
  , deleteResourceType
    -- Tags
  , getTags
  , addTag
  , updateTag
  , deleteTag
    -- Addresses
  , getAddresses
  , addAddress
  , updateAddress
  , deleteAddress
    -- Usage stats
  , getUsageStats
  , addUsageStat
  , updateUsageStat
  , deleteUsageStat
    -- Resources (with recursive handling)
  , getResources
  , addResource
  , updateResource
  , deleteResource
  , getAllResources
    -- Resource-tags (join)
  , getResourceTags
  , addResourceTag
  , deleteResourceTag
  , tagExists
  , typeExists
  , userExists
  , resourceExists
  , authorExists
  ) where
import qualified Database.MySQL.Base as MySQL
import qualified System.IO.Streams as Streams
import qualified Data.ByteString.Lazy.Char8 as LBS
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import qualified Data.Text.Encoding.Error as TEE
import Data.Int (Int64)
import Data.Maybe (fromMaybe)
import qualified Data.Text as T


-- import models/parsers
-- Override models/parsers here to follow the pattern

-- import Models.Author (Author(..), parseAuthor)
-- import Models.Resource (Resource(..), parseResource)
-- import Models.User (User(..), parseUser)
-- import Models.ResourceType (ResourceType(..), parseResourceType)
-- import Models.Address (Address(..), parseAddress)
-- import Models.UsageStat (UsageStat(..), parseUsage)
-- import Models.Tag (Tag(..), parseTag)
-- import Models.ResourceTag (ResourceTag(..))

-- === Auxiliary functions===

maybeInt :: MySQL.MySQLValue -> Maybe Int
maybeInt (MySQL.MySQLInt32 i) = Just (fromIntegral i)
maybeInt (MySQL.MySQLInt64 i) = Just (fromIntegral i)
maybeInt _ = Nothing

maybeText :: MySQL.MySQLValue -> Maybe String
maybeText (MySQL.MySQLText t) = Just (T.unpack t)
maybeText (MySQL.MySQLBytes bs) = Just (T.unpack $ TE.decodeUtf8With TEE.lenientDecode bs)
maybeText _ = Nothing

-- === helpers for SQL ===
getLastInsertId :: MySQL.MySQLConn -> IO Int64
getLastInsertId conn = do
  (_defs, is) <- MySQL.query_ conn "SELECT LAST_INSERT_ID()"
  rows <- Streams.toList is
  case rows of
    [[MySQL.MySQLInt64 i]] -> return i
    [[MySQL.MySQLInt32 i]] -> return (fromIntegral i)
    _ -> error "Cannot fetch last insert ID"

-- ==============================================================================
-- AUTHORS
-- ==============================================================================

data Author = Author
    { authorId      :: Maybe Int
    , authorName    :: Maybe String
    , authorAffil   :: Maybe String
    } deriving (Show, Eq)

parseAuthor :: [MySQL.MySQLValue] -> Author
parseAuthor [i, n, a] =
    Author (maybeInt i) (maybeText n) (maybeText a)
parseAuthor _ = error "Unexpected author row"

getAuthors :: MySQL.MySQLConn -> IO [Author]
getAuthors conn = do
    (_defs, is) <- MySQL.query_ conn "SELECT id, name, affiliation FROM authors"
    rows <- Streams.toList is
    return $ map parseAuthor rows



addAuthor :: MySQL.MySQLConn -> String -> Maybe String -> IO Int64
addAuthor conn name affil = do
    let sql = "INSERT INTO authors (name, affiliation) VALUES (?, ?)"
    stmt <- MySQL.prepareStmt conn sql
    okResult <- MySQL.executeStmt conn stmt [ MySQL.MySQLText (T.pack name)
                                             , maybe MySQL.MySQLNull (MySQL.MySQLText . T.pack) affil
                                             ]
    MySQL.closeStmt conn stmt
    return (fromIntegral (MySQL.okLastInsertID okResult))

updateAuthor :: MySQL.MySQLConn -> Int -> String -> Maybe String -> IO ()
updateAuthor conn aid name affil = do
    let sql = "UPDATE authors SET name=?, affiliation=? WHERE id=?"
    stmt <- MySQL.prepareStmt conn sql
    MySQL.executeStmt conn stmt
        [ MySQL.MySQLText (T.pack name)
        , maybe MySQL.MySQLNull (MySQL.MySQLText . T.pack) affil
        , MySQL.MySQLInt32 (fromIntegral aid)
        ]
    MySQL.closeStmt conn stmt

deleteAuthor :: MySQL.MySQLConn -> Int -> IO ()
deleteAuthor conn aid = do
    let sql = "DELETE FROM authors WHERE id=?"
    stmt <- MySQL.prepareStmt conn sql
    MySQL.executeStmt conn stmt [MySQL.MySQLInt32 (fromIntegral aid)]
    MySQL.closeStmt conn stmt

---
-- ==============================================================================
-- USERS
-- ==============================================================================

data User = User
    { userId      :: Maybe Int
    , userName    :: Maybe String
    , userEmail   :: Maybe String
    } deriving (Show, Eq)

parseUser :: [MySQL.MySQLValue] -> User
parseUser [i, n, e] = User (maybeInt i) (maybeText n) (maybeText e)
parseUser _ = error "Unexpected user row"

getUsers :: MySQL.MySQLConn -> IO [User]
getUsers conn = do
    (_defs, is) <- MySQL.query_ conn "SELECT id, username, email FROM users"
    rows <- Streams.toList is
    return $ map parseUser rows

addUser :: MySQL.MySQLConn -> String -> String -> IO ()
addUser conn username email = do
    let sql = "INSERT INTO users (username, email) VALUES (?, ?)"
    stmt <- MySQL.prepareStmt conn sql
    MySQL.executeStmt conn stmt [ MySQL.MySQLText (T.pack username)
                                 , MySQL.MySQLText (T.pack email)
                                 ]
    MySQL.closeStmt conn stmt

updateUser :: MySQL.MySQLConn -> Int -> String -> String -> IO ()
updateUser conn uid username email = do
    let sql = "UPDATE users SET username=?, email=? WHERE id=?"
    stmt <- MySQL.prepareStmt conn sql
    MySQL.executeStmt conn stmt [ MySQL.MySQLText (T.pack username)
                                 , MySQL.MySQLText (T.pack email)
                                 , MySQL.MySQLInt32 (fromIntegral uid)
                                 ]
    MySQL.closeStmt conn stmt

deleteUser :: MySQL.MySQLConn -> Int -> IO ()
deleteUser conn uid = do
    let sql = "DELETE FROM users WHERE id=?"
    stmt <- MySQL.prepareStmt conn sql
    MySQL.executeStmt conn stmt [MySQL.MySQLInt32 (fromIntegral uid)]
    MySQL.closeStmt conn stmt

---
-- ==============================================================================
-- RESOURCE TYPES
-- ==============================================================================

data ResourceType = ResourceType
    { resourceTypeId    :: Maybe Int
    , resourceTypeName  :: Maybe String
    } deriving (Show, Eq)

parseResourceType :: [MySQL.MySQLValue] -> ResourceType
parseResourceType [i, n] = ResourceType (maybeInt i) (maybeText n)
parseResourceType _ = error "Unexpected resource type row"

getResourceTypes :: MySQL.MySQLConn -> IO [ResourceType]
getResourceTypes conn = do
    (_defs, is) <- MySQL.query_ conn "SELECT id, name FROM resource_types"
    rows <- Streams.toList is
    return $ map parseResourceType rows

addResourceType :: MySQL.MySQLConn -> String -> IO ()
addResourceType conn name = do
    let sql = "INSERT INTO resource_types (name) VALUES (?)"
    stmt <- MySQL.prepareStmt conn sql
    MySQL.executeStmt conn stmt [MySQL.MySQLText (T.pack name)]
    MySQL.closeStmt conn stmt

updateResourceType :: MySQL.MySQLConn -> Int -> String -> IO ()
updateResourceType conn tid name = do
    let sql = "UPDATE resource_types SET name=? WHERE id=?"
    stmt <- MySQL.prepareStmt conn sql
    MySQL.executeStmt conn stmt [MySQL.MySQLText (T.pack name), MySQL.MySQLInt32 (fromIntegral tid)]
    MySQL.closeStmt conn stmt

deleteResourceType :: MySQL.MySQLConn -> Int -> IO ()
deleteResourceType conn tid = do
    let sql = "DELETE FROM resource_types WHERE id=?"
    stmt <- MySQL.prepareStmt conn sql
    MySQL.executeStmt conn stmt [MySQL.MySQLInt32 (fromIntegral tid)]
    MySQL.closeStmt conn stmt

---
-- ==============================================================================
-- TAGS
-- ==============================================================================

data Tag = Tag
    { tagId   :: Maybe Int
    , tagName :: Maybe String
    } deriving (Show, Eq)

parseTag :: [MySQL.MySQLValue] -> Tag
parseTag [i, n] = Tag (maybeInt i) (maybeText n)
parseTag _ = error "Unexpected tag row"

getTags :: MySQL.MySQLConn -> IO [Tag]
getTags conn = do
    (_defs, is) <- MySQL.query_ conn "SELECT id, name FROM tags"
    rows <- Streams.toList is
    return $ map parseTag rows

addTag :: MySQL.MySQLConn -> String -> IO ()
addTag conn name = do
    let sql = "INSERT INTO tags (name) VALUES (?)"
    stmt <- MySQL.prepareStmt conn sql
    MySQL.executeStmt conn stmt [MySQL.MySQLText (T.pack name)]
    MySQL.closeStmt conn stmt

updateTag :: MySQL.MySQLConn -> Int -> String -> IO ()
updateTag conn tid name = do
    let sql = "UPDATE tags SET name=? WHERE id=?"
    stmt <- MySQL.prepareStmt conn sql
    MySQL.executeStmt conn stmt [MySQL.MySQLText (T.pack name), MySQL.MySQLInt32 (fromIntegral tid)]
    MySQL.closeStmt conn stmt

deleteTag :: MySQL.MySQLConn -> Int -> IO ()
deleteTag conn tid = do
    let sql = "DELETE FROM tags WHERE id=?"
    stmt <- MySQL.prepareStmt conn sql
    MySQL.executeStmt conn stmt [MySQL.MySQLInt32 (fromIntegral tid)]
    MySQL.closeStmt conn stmt

---
-- ==============================================================================
-- ADDRESSES
-- ==============================================================================

data Address = Address
    { addressId       :: Maybe Int
    , addressResId    :: Maybe Int
    , addressUrl      :: Maybe String
    } deriving (Show, Eq)

parseAddress :: [MySQL.MySQLValue] -> Address
parseAddress [i, r, u] = Address (maybeInt i) (maybeInt r) (maybeText u)
parseAddress _ = error "Unexpected address row"

getAddresses :: MySQL.MySQLConn -> IO [Address]
getAddresses conn = do
    (_defs, is) <- MySQL.query_ conn "SELECT id, resource_id, url FROM addresses"
    rows <- Streams.toList is
    return $ map parseAddress rows

addAddress :: MySQL.MySQLConn -> Int -> String -> IO ()
addAddress conn resId url = do
    let sql = "INSERT INTO addresses (resource_id, url) VALUES (?, ?)"
    stmt <- MySQL.prepareStmt conn sql
    MySQL.executeStmt conn stmt [ MySQL.MySQLInt32 (fromIntegral resId)
                                 , MySQL.MySQLText (T.pack url)
                                 ]
    MySQL.closeStmt conn stmt

updateAddress :: MySQL.MySQLConn -> Int -> Int -> String -> IO ()
updateAddress conn aid resId url = do
    let sql = "UPDATE addresses SET resource_id=?, url=? WHERE id=?"
    stmt <- MySQL.prepareStmt conn sql
    MySQL.executeStmt conn stmt [ MySQL.MySQLInt32 (fromIntegral resId)
                                 , MySQL.MySQLText (T.pack url)
                                 , MySQL.MySQLInt32 (fromIntegral aid)
                                 ]
    MySQL.closeStmt conn stmt

deleteAddress :: MySQL.MySQLConn -> Int -> IO ()
deleteAddress conn aid = do
    let sql = "DELETE FROM addresses WHERE id=?"
    stmt <- MySQL.prepareStmt conn sql
    MySQL.executeStmt conn stmt [MySQL.MySQLInt32 (fromIntegral aid)]
    MySQL.closeStmt conn stmt

---
-- ==============================================================================
-- USAGE_STATS
-- ==============================================================================

data UsageStat = UsageStat
    { usageId        :: Maybe Int
    , usageResId     :: Maybe Int
    , usageUserId    :: Maybe Int
    , usageLastAccess:: Maybe String
    , usageCount     :: Maybe Int
    } deriving (Show, Eq)

parseUsageStat :: [MySQL.MySQLValue] -> UsageStat
parseUsageStat [i, r, u, l, c] = UsageStat (maybeInt i) (maybeInt r) (maybeInt u) (maybeText l) (maybeInt c)
parseUsageStat _ = error "Unexpected usage stat row"

getUsageStats :: MySQL.MySQLConn -> IO [UsageStat]
getUsageStats conn = do
    (_defs, is) <- MySQL.query_ conn "SELECT id, resource_id, user_id, last_access, access_count FROM usage_stats"
    rows <- Streams.toList is
    return $ map parseUsageStat rows

addUsageStat :: MySQL.MySQLConn -> Int -> Int -> String -> Int -> IO ()
addUsageStat conn resId userId lastAccess accessCount = do
    let sql = "INSERT INTO usage_stats (resource_id, user_id, last_access, access_count) VALUES (?, ?, ?, ?)"
    stmt <- MySQL.prepareStmt conn sql
    MySQL.executeStmt conn stmt [ MySQL.MySQLInt32 (fromIntegral resId)
                                 , MySQL.MySQLInt32 (fromIntegral userId)
                                 , MySQL.MySQLText (T.pack lastAccess)
                                 , MySQL.MySQLInt32 (fromIntegral accessCount)
                                 ]
    MySQL.closeStmt conn stmt

updateUsageStat :: MySQL.MySQLConn -> Int -> Int -> Int -> String -> Int -> IO ()
updateUsageStat conn uid resId userId lastAccess accessCount = do
    let sql = "UPDATE usage_stats SET resource_id=?, user_id=?, last_access=?, access_count=? WHERE id=?"
    stmt <- MySQL.prepareStmt conn sql
    MySQL.executeStmt conn stmt [ MySQL.MySQLInt32 (fromIntegral resId)
                                 , MySQL.MySQLInt32 (fromIntegral userId)
                                 , MySQL.MySQLText (T.pack lastAccess)
                                 , MySQL.MySQLInt32 (fromIntegral accessCount)
                                 , MySQL.MySQLInt32 (fromIntegral uid)
                                 ]
    MySQL.closeStmt conn stmt

deleteUsageStat :: MySQL.MySQLConn -> Int -> IO ()
deleteUsageStat conn uid = do
    let sql = "DELETE FROM usage_stats WHERE id=?"
    stmt <- MySQL.prepareStmt conn sql
    MySQL.executeStmt conn stmt [MySQL.MySQLInt32 (fromIntegral uid)]
    MySQL.closeStmt conn stmt

---
-- ==============================================================================
-- RESOURCES
-- ==============================================================================

data Resource = Resource
    { resId       :: Maybe Int
    , resTitle    :: Maybe String
    , resAuthorId :: Maybe Int
    , resAnnot    :: Maybe String
    , resTypeId   :: Maybe Int
    , resPurpose  :: Maybe String
    , resOpenDate :: Maybe String
    , resUsageTerm:: Maybe Int
    , resConditions:: Maybe String
    } deriving (Show, Eq)

parseResource :: [MySQL.MySQLValue] -> Resource
parseResource [i, tit, authId, ann, typeId, purp, opDat, useTerm, useCond] =
    Resource (maybeInt i) (maybeText tit) (maybeInt authId) (maybeText ann) (maybeInt typeId) (maybeText purp) (maybeText opDat) (maybeInt useTerm) (maybeText useCond)
parseResource _ = error "Unexpected resource row"

getAllResources :: MySQL.MySQLConn -> IO [Resource]
getAllResources conn = do
    let sql = "SELECT id, title, author_id, annotation, type_id, purpose, open_date, usage_term, usage_conditions FROM resources"
    stmt <- MySQL.prepareStmt conn sql
    (_defs, is) <- MySQL.queryStmt conn stmt []
    rows <- Streams.toList is
    MySQL.closeStmt conn stmt
    return $ map parseResource rows

getResources :: MySQL.MySQLConn -> String -> IO [Resource]
getResources conn keyword = do
    let sql = "SELECT id, title, author_id, annotation, type_id, purpose, open_date, usage_term, usage_conditions FROM resources WHERE title LIKE ? OR annotation LIKE ?"
    let pat = "%" ++ keyword ++ "%"
    stmt <- MySQL.prepareStmt conn sql
    (_defs, is) <- MySQL.queryStmt conn stmt [MySQL.MySQLText (T.pack pat), MySQL.MySQLText (T.pack pat)]
    rows <- Streams.toList is
    MySQL.closeStmt conn stmt
    return $ map parseResource rows

addResource :: MySQL.MySQLConn -> String -> Maybe Int -> Maybe String -> Maybe Int -> Maybe String -> Maybe String -> Maybe Int -> Maybe String -> IO ()
addResource conn title authId annot typeId purpose openDate usageTerm conditions = do
    let sql = "INSERT INTO resources (title, author_id, annotation, type_id, purpose, open_date, usage_term, usage_conditions) VALUES (?, ?, ?, ?, ?, ?, ?, ?)"
    stmt <- MySQL.prepareStmt conn sql
    MySQL.executeStmt conn stmt [ MySQL.MySQLText (T.pack title)
                                 , maybe MySQL.MySQLNull (MySQL.MySQLInt32 . fromIntegral) authId
                                 , maybe MySQL.MySQLNull (MySQL.MySQLText . T.pack) annot
                                 , maybe MySQL.MySQLNull (MySQL.MySQLInt32 . fromIntegral) typeId
                                 , maybe MySQL.MySQLNull (MySQL.MySQLText . T.pack) purpose
                                 , maybe MySQL.MySQLNull (MySQL.MySQLText . T.pack) openDate
                                 , maybe MySQL.MySQLNull (MySQL.MySQLInt32 . fromIntegral) usageTerm
                                 , maybe MySQL.MySQLNull (MySQL.MySQLText . T.pack) conditions
                                 ]
    MySQL.closeStmt conn stmt

updateResource :: MySQL.MySQLConn -> Int -> String -> Maybe Int -> Maybe String -> Maybe Int -> Maybe String -> Maybe String -> Maybe Int -> Maybe String -> IO ()
updateResource conn rid title authId annot typeId purpose openDate usageTerm conditions = do
    let sql = "UPDATE resources SET title=?, author_id=?, annotation=?, type_id=?, purpose=?, open_date=?, usage_term=?, usage_conditions=? WHERE id=?"
    stmt <- MySQL.prepareStmt conn sql
    MySQL.executeStmt conn stmt [ MySQL.MySQLText (T.pack title)
                                 , maybe MySQL.MySQLNull (MySQL.MySQLInt32 . fromIntegral) authId
                                 , maybe MySQL.MySQLNull (MySQL.MySQLText . T.pack) annot
                                 , maybe MySQL.MySQLNull (MySQL.MySQLInt32 . fromIntegral) typeId
                                 , maybe MySQL.MySQLNull (MySQL.MySQLText . T.pack) purpose
                                 , maybe MySQL.MySQLNull (MySQL.MySQLText . T.pack) openDate
                                 , maybe MySQL.MySQLNull (MySQL.MySQLInt32 . fromIntegral) usageTerm
                                 , maybe MySQL.MySQLNull (MySQL.MySQLText . T.pack) conditions
                                 , MySQL.MySQLInt32 (fromIntegral rid)
                                 ]
    MySQL.closeStmt conn stmt

deleteResource :: MySQL.MySQLConn -> Int -> IO ()
deleteResource conn rid = do
    let sql = "DELETE FROM resources WHERE id=?"
    stmt <- MySQL.prepareStmt conn sql
    MySQL.executeStmt conn stmt [MySQL.MySQLInt32 (fromIntegral rid)]
    MySQL.closeStmt conn stmt

---
-- ==============================================================================
-- RESOURCE_TAGS
-- ==============================================================================

data ResourceTag = ResourceTag
    { rtResId :: Maybe Int
    , rtTagId :: Maybe Int
    } deriving (Show, Eq)

parseResourceTag :: [MySQL.MySQLValue] -> ResourceTag
parseResourceTag [resId, tagId] = ResourceTag (maybeInt resId) (maybeInt tagId)
parseResourceTag _ = error "Unexpected resource tag row"

getResourceTags :: MySQL.MySQLConn -> IO [ResourceTag]
getResourceTags conn = do
    (_defs, is) <- MySQL.query_ conn "SELECT resource_id, tag_id FROM resource_tags"
    rows <- Streams.toList is
    return $ map parseResourceTag rows

addResourceTag :: MySQL.MySQLConn -> Int -> Int -> IO ()
addResourceTag conn rid tid = do
    let sql = "INSERT INTO resource_tags (resource_id, tag_id) VALUES (?, ?)"
    stmt <- MySQL.prepareStmt conn sql
    MySQL.executeStmt conn stmt [ MySQL.MySQLInt32 (fromIntegral rid)
                                 , MySQL.MySQLInt32 (fromIntegral tid)
                                 ]
    MySQL.closeStmt conn stmt

deleteResourceTag :: MySQL.MySQLConn -> Int -> Int -> IO ()
deleteResourceTag conn rid tid = do
    let sql = "DELETE FROM resource_tags WHERE resource_id=? AND tag_id=?"
    stmt <- MySQL.prepareStmt conn sql
    MySQL.executeStmt conn stmt [ MySQL.MySQLInt32 (fromIntegral rid)
                                 , MySQL.MySQLInt32 (fromIntegral tid)
                                 ]
    MySQL.closeStmt conn stmt





-- ===================== Existence tests =====================

-- author
authorExists :: MySQL.MySQLConn -> Int64 -> IO Bool
authorExists conn aid = do
    (defs, is) <- MySQL.query conn "SELECT COUNT(*) FROM authors WHERE id = ?" [MySQL.MySQLInt64 aid]
    rows <- Streams.toList is
    case rows of
        [[MySQL.MySQLInt64 n]] -> return (n > 0)
        _ -> return False

-- resource
resourceExists :: MySQL.MySQLConn -> Int64 -> IO Bool
resourceExists conn rid = do
    (defs, is) <- MySQL.query conn "SELECT COUNT(*) FROM resources WHERE id = ?" [MySQL.MySQLInt64 rid]
    rows <- Streams.toList is
    case rows of
        [[MySQL.MySQLInt64 n]] -> return (n > 0)
        _ -> return False

-- user
userExists :: MySQL.MySQLConn -> Int64 -> IO Bool
userExists conn uid = do
    (defs, is) <- MySQL.query conn "SELECT COUNT(*) FROM users WHERE id = ?" [MySQL.MySQLInt64 uid]
    rows <- Streams.toList is
    case rows of
        [[MySQL.MySQLInt64 n]] -> return (n > 0)
        _ -> return False

-- type
typeExists :: MySQL.MySQLConn -> Int64 -> IO Bool
typeExists conn tid = do
    (defs, is) <- MySQL.query conn "SELECT COUNT(*) FROM resource_types WHERE id = ?" [MySQL.MySQLInt64 tid]
    rows <- Streams.toList is
    case rows of
        [[MySQL.MySQLInt64 n]] -> return (n > 0)
        _ -> return False

-- tag
tagExists :: MySQL.MySQLConn -> Int64 -> IO Bool
tagExists conn tid = do
    (defs, is) <- MySQL.query conn "SELECT COUNT(*) FROM tags WHERE id = ?" [MySQL.MySQLInt64 tid]
    rows <- Streams.toList is
    case rows of
        [[MySQL.MySQLInt64 n]] -> return (n > 0)
        _ -> return False
