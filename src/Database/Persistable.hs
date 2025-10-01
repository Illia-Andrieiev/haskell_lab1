{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE FlexibleInstances #-}

module Database.Persistable
    ( Persistable(..)
    , insertEntity
    , updateEntity
    , deleteEntity
    ) where

import Database.MySQL.Base
import Data.Int (Int64)
import qualified Data.ByteString.Lazy.Char8 as LBS

-- | A class for entities that can be stored in a database
class Persistable a where
    tableName :: a -> String
    toColumns :: a -> [(String, MySQLValue)]

-- | Inserting an entity with the return of the last insert ID
insertEntity :: Persistable a => MySQLConn -> a -> IO Int64
insertEntity conn entity = do
    let cols = map fst $ toColumns entity
        vals = map snd $ toColumns entity
        sql = "INSERT INTO " ++ tableName entity ++
              " (" ++ commaSep cols ++ ") VALUES (" ++ placeholders (length vals) ++ ")"
    stmt <- prepareStmt conn (Query $ LBS.pack sql)
    ok <- executeStmt conn stmt vals   -- ok :: OK
    closeStmt conn stmt
    return (fromIntegral (okLastInsertID ok))

-- | Updating an entity by ID
updateEntity :: Persistable a => MySQLConn -> Int64 -> a -> IO ()
updateEntity conn eid entity = do
    let colsVals = toColumns entity
        setExpr = commaSep $ map (\(c, _) -> c ++ "=?") colsVals
        vals = map snd colsVals
        sql = "UPDATE " ++ tableName entity ++ " SET " ++ setExpr ++ " WHERE id=?"
    stmt <- prepareStmt conn (Query $ LBS.pack sql)
    _ <- executeStmt conn stmt (vals ++ [MySQLInt64 eid])
    closeStmt conn stmt

-- | Deleting an entity by ID
deleteEntity :: Persistable a => MySQLConn -> a -> Int64 -> IO ()
deleteEntity conn entity eid = do
    let sql = "DELETE FROM " ++ tableName entity ++ " WHERE id=?"
    stmt <- prepareStmt conn (Query $ LBS.pack sql)
    _ <- executeStmt conn stmt [MySQLInt64 eid]
    closeStmt conn stmt

-- | helpers
commaSep :: [String] -> String
commaSep [] = ""
commaSep xs = foldr1 (\a b -> a ++ "," ++ b) xs

placeholders :: Int -> String
placeholders n
    | n <= 0    = ""
    | otherwise = foldr1 (\a b -> a ++ "," ++ b) (replicate n "?")
