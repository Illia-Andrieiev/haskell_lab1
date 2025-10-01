{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE UnicodeSyntax #-}


module Main where

import Database.Queries
import qualified Database.MySQL.Base as MySQL
import System.IO (hFlush, stdout)
import Control.Exception (bracket)
import Control.Monad (when)
import Data.Int (Int64)
import Data.Maybe (isJust)
import Data.Time.Calendar (Day)
import Data.Time.Format (parseTimeM, defaultTimeLocale)
import Text.Read (readMaybe)

-- ==========================
-- Helper functions
-- ==========================

-- Function to request a date with format validation
-- Keeps asking the user until a correct YYYY-MM-DD format is entered
promptDate :: String -> IO String
promptDate s = do
    putStr s
    putStr " (format: YYYY-MM-DD): "
    dateStr <- getLine
    let parsedDate = parseTimeM True defaultTimeLocale "%Y-%m-%d" dateStr :: Maybe Day
    if isJust parsedDate
        then return dateStr
        else do
            putStrLn "Invalid date format. Please enter in the format YYYY-MM-DD."
            promptDate s

prompt :: String -> IO String
prompt msg = putStr (msg ++ ": ") >> hFlush stdout >> getLine

promptInt :: String -> IO Int
promptInt msg = do
    s <- prompt msg
    case reads s of
        [(v, "")] -> return v
        _ -> putStrLn "Please enter a valid number" >> promptInt msg

promptInt64 :: String -> IO Int64
promptInt64 msg = do
    s <- prompt msg
    case reads s of
        [(v, "")] -> return v
        _ -> putStrLn "Please enter a valid number" >> promptInt64 msg

-- Check if an entity exists
ensureExists :: String -> IO Bool -> IO Bool
ensureExists name action = do
    exists <- action
    if not exists
        then putStrLn (name ++ " with this ID was not found!") >> return False
        else return True

-- ==========================
-- Main menu
-- ==========================
main :: IO ()
main = do
    bracket (MySQL.connect MySQL.defaultConnectInfo
                    { MySQL.ciUser = "root"
                    , MySQL.ciPassword = "Aa2324252627*"
                    , MySQL.ciDatabase = "DeptResources"
                    }) MySQL.close $ \conn -> do
        menuLoop conn

menuLoop :: MySQL.MySQLConn -> IO ()
menuLoop conn = do
    putStrLn "\n=== Main Menu ==="
    putStrLn "1. CRUD Authors"
    putStrLn "2. CRUD Users"
    putStrLn "3. CRUD Resource Types"
    putStrLn "4. CRUD Tags"
    putStrLn "5. CRUD Addresses"
    putStrLn "6. CRUD Usage Stats"
    putStrLn "7. CRUD Resources"
    putStrLn "8. CRUD Resource-Tags"
    putStrLn "0. Exit"
    choice <- prompt "Choose an option"
    case choice of
        "1" -> crudAuthors conn >> menuLoop conn
        "2" -> crudUsers conn >> menuLoop conn
        "3" -> crudResourceTypes conn >> menuLoop conn
        "4" -> crudTags conn >> menuLoop conn
        "5" -> crudAddresses conn >> menuLoop conn
        "6" -> crudUsageStats conn >> menuLoop conn
        "7" -> crudResources conn >> menuLoop conn
        "8" -> crudResourceTags conn >> menuLoop conn
        "0" -> putStrLn "Exiting..."
        _   -> putStrLn "Invalid choice"

-- ================================
-- CRUD Authors
-- ================================
crudAuthors :: MySQL.MySQLConn -> IO ()
crudAuthors conn = do
    putStrLn "\n--- Authors ---"
    putStrLn "1. Show all"
    putStrLn "2. Add"
    putStrLn "3. Update"
    putStrLn "4. Delete"
    putStrLn "0. Back"
    c <- prompt "Choose"
    case c of
        "1" -> getAuthors conn >>= mapM_ print
        "2" -> do
            name <- prompt "Author name"
            affil <- prompt "Affiliation"
            _ <- addAuthor conn name (Just affil)
            putStrLn "Author added"
        "3" -> do
            aid <- promptInt64 "Author ID"
            ok <- ensureExists "Author" (authorExists conn aid)
            when ok $ do
                name <- prompt "New name"
                affil <- prompt "New affiliation"
                updateAuthor conn (fromIntegral aid) name (Just affil)
                putStrLn "Author updated"
        "4" -> do
            aid <- promptInt64 "Author ID"
            ok <- ensureExists "Author" (authorExists conn aid)
            when ok $ do
                deleteAuthor conn (fromIntegral aid)
                putStrLn "Author deleted"
        "0" -> return ()
        _ -> putStrLn "Invalid choice"

-- ================================
-- CRUD Users
-- ================================
crudUsers :: MySQL.MySQLConn -> IO ()
crudUsers conn = do
    putStrLn "\n--- Users ---"
    putStrLn "1. Show all"
    putStrLn "2. Add"
    putStrLn "3. Update"
    putStrLn "4. Delete"
    putStrLn "0. Back"
    c <- prompt "Choose"
    case c of
        "1" -> getUsers conn >>= mapM_ print
        "2" -> do
            uname <- prompt "Username"
            email <- prompt "Email"
            _ <- addUser conn uname email
            putStrLn "User added"
        "3" -> do
            uid <- promptInt64 "User ID"
            ok <- ensureExists "User" (userExists conn uid)
            when ok $ do
                uname <- prompt "New username"
                email <- prompt "New email"
                updateUser conn (fromIntegral uid) uname email
                putStrLn "User updated"
        "4" -> do
            uid <- promptInt64 "User ID"
            ok <- ensureExists "User" (userExists conn uid)
            when ok $ do
                deleteUser conn (fromIntegral uid)
                putStrLn "User deleted"
        "0" -> return ()
        _ -> putStrLn "Invalid choice"

-- ================================
-- CRUD Resource Types
-- ================================
crudResourceTypes :: MySQL.MySQLConn -> IO ()
crudResourceTypes conn = do
    putStrLn "\n--- Resource Types ---"
    putStrLn "1. Show all"
    putStrLn "2. Add"
    putStrLn "3. Update"
    putStrLn "4. Delete"
    putStrLn "0. Back"
    c <- prompt "Choose"
    case c of
        "1" -> getResourceTypes conn >>= mapM_ print
        "2" -> do
            name <- prompt "Resource type name"
            _ <- addResourceType conn name
            putStrLn "Resource type added"
        "3" -> do
            tid <- promptInt64 "Resource type ID"
            ok <- ensureExists "Resource type" (typeExists conn tid)
            when ok $ do
                name <- prompt "New name"
                updateResourceType conn (fromIntegral tid) name
                putStrLn "Resource type updated"
        "4" -> do
            tid <- promptInt64 "Resource type ID"
            ok <- ensureExists "Resource type" (typeExists conn tid)
            when ok $ do
                deleteResourceType conn (fromIntegral tid)
                putStrLn "Resource type deleted"
        "0" -> return ()
        _ -> putStrLn "Invalid choice"

-- ================================
-- CRUD Tags
-- ================================
crudTags :: MySQL.MySQLConn -> IO ()
crudTags conn = do
    putStrLn "\n--- Tags ---"
    putStrLn "1. Show all"
    putStrLn "2. Add"
    putStrLn "3. Update"
    putStrLn "4. Delete"
    putStrLn "0. Back"
    c <- prompt "Choose"
    case c of
        "1" -> getTags conn >>= mapM_ print
        "2" -> do
            name <- prompt "Tag name"
            _ <- addTag conn name
            putStrLn "Tag added"
        "3" -> do
            tid <- promptInt64 "Tag ID"
            ok <- ensureExists "Tag" (tagExists conn tid)
            when ok $ do
                name <- prompt "New name"
                updateTag conn (fromIntegral tid) name
                putStrLn "Tag updated"
        "4" -> do
            tid <- promptInt64 "Tag ID"
            ok <- ensureExists "Tag" (tagExists conn tid)
            when ok $ do
                deleteTag conn (fromIntegral tid)
                putStrLn "Tag deleted"
        "0" -> return ()
        _ -> putStrLn "Invalid choice"

-- ================================
-- CRUD Addresses
-- ================================
crudAddresses :: MySQL.MySQLConn -> IO ()
crudAddresses conn = do
    putStrLn "\n--- Addresses ---"
    putStrLn "1. Show all"
    putStrLn "2. Add"
    putStrLn "3. Update"
    putStrLn "4. Delete"
    putStrLn "0. Back"
    c <- prompt "Choose"
    case c of
        "1" -> getAddresses conn >>= mapM_ print
        "2" -> do
            rid <- promptInt64 "Resource ID"
            ok <- ensureExists "Resource" (resourceExists conn rid)
            when ok $ do
                url <- prompt "URL"
                _ <- addAddress conn (fromIntegral rid) url
                putStrLn "Address added"
        "3" -> do
            aid <- promptInt64 "Address ID"
            rid <- promptInt64 "New resource ID"
            url <- prompt "New URL"
            updateAddress conn (fromIntegral aid) (fromIntegral rid) url
            putStrLn "Address updated"
        "4" -> do
            aid <- promptInt64 "Address ID"
            deleteAddress conn (fromIntegral aid)
            putStrLn "Address deleted"
        "0" -> return ()
        _ -> putStrLn "Invalid choice"

-- ================================
-- CRUD Usage Stats
-- ================================
crudUsageStats :: MySQL.MySQLConn -> IO ()
crudUsageStats conn = do
    putStrLn "\n--- Usage Stats ---"
    putStrLn "1. Show all"
    putStrLn "2. Add"
    putStrLn "3. Update"
    putStrLn "4. Delete"
    putStrLn "0. Back"
    c <- prompt "Choose"
    case c of
        "1" -> getUsageStats conn >>= mapM_ print
        "2" -> do
            rid <- promptInt64 "Resource ID"
            uid <- promptInt64 "User ID"
            okR <- ensureExists "Resource" (resourceExists conn rid)
            okU <- ensureExists "User" (userExists conn uid)
            when (okR && okU) $ do
                lastAccess <- promptDate "Last access"
                cnt <- promptInt "Usage count"
                _ <- addUsageStat conn (fromIntegral rid) (fromIntegral uid) lastAccess cnt
                putStrLn "Usage stat added"
        "3" -> do
            usid <- promptInt64 "Usage stat ID"
            rid <- promptInt64 "Resource ID"
            uid <- promptInt64 "User ID"
            lastAccess <- promptDate "Last access"
            cnt <- promptInt "Usage count"
            updateUsageStat conn (fromIntegral usid) (fromIntegral rid) (fromIntegral uid) lastAccess cnt
            putStrLn "Usage stat updated"
        "4" -> do
            usid <- promptInt64 "Usage stat ID"
            deleteUsageStat conn (fromIntegral usid)
            putStrLn "Usage stat deleted"
        "0" -> return ()
        _ -> putStrLn "Invalid choice"

-- ================================
-- CRUD Resources
-- ================================
crudResources :: MySQL.MySQLConn -> IO ()
crudResources conn = do
    putStrLn "\n--- Resources ---"
    putStrLn "1. Show all"
    putStrLn "2. Search by Title"
    putStrLn "3. Add"
    putStrLn "4. Update"
    putStrLn "5. Delete"
    putStrLn "0. Back"
    c <- prompt "Choose"
    case c of
        "1" -> getAllResources conn >>= mapM_ print
        "2" -> do
            kw <- prompt "Keyword"
            getResources conn kw >>= mapM_ print
        "3" -> do
            title <- prompt "Title"
            authId <- promptInt64 "Author ID"
            typeId <- promptInt64 "Resource type ID"
            annot <- prompt "Annotation"
            purpose <- prompt "Purpose"
            openDate <- promptDate "Open date"
            usageTerm <- promptInt "Usage term"
            conditions <- prompt "Usage conditions"
            okA <- ensureExists "Author" (authorExists conn authId)
            okT <- ensureExists "Resource type" (typeExists conn typeId)
            when (okA && okT) $ do
                _ <- addResource conn title (Just (fromIntegral authId)) (Just annot) (Just (fromIntegral typeId))
                                         (Just purpose) (Just openDate) (Just usageTerm) (Just conditions)
                putStrLn "Resource added"
        "4" -> do
            rid <- promptInt64 "Resource ID"
            ok <- ensureExists "Resource" (resourceExists conn rid)
            when ok $ do
                title <- prompt "Title"
                authId <- promptInt64 "Author ID"
                typeId <- promptInt64 "Resource type ID"
                annot <- prompt "Annotation"
                purpose <- prompt "Purpose"
                openDate <- promptDate "Open date"
                usageTerm <- promptInt "Usage term"
                conditions <- prompt "Usage conditions"
                updateResource conn (fromIntegral rid) title (Just (fromIntegral authId)) (Just annot) (Just (fromIntegral typeId))
                                      (Just purpose) (Just openDate) (Just usageTerm) (Just conditions)
                putStrLn "Resource updated"
        "5" -> do
            rid <- promptInt64 "Resource ID"
            ok <- ensureExists "Resource" (resourceExists conn rid)
            when ok $ do
                deleteResource conn (fromIntegral rid)
                putStrLn "Resource deleted"
        "0" -> return ()
        _ -> putStrLn "Invalid choice"

-- ================================
-- CRUD ResourceTags
-- ================================
crudResourceTags :: MySQL.MySQLConn -> IO ()
crudResourceTags conn = do
    putStrLn "\n--- Resource-Tags ---"
    putStrLn "1. Show all"
    putStrLn "2. Add tag to resource"
    putStrLn "3. Remove tag from resource"
    putStrLn "0. Back"
    c <- prompt "Choose"
    case c of
        "1" -> getResourceTags conn >>= mapM_ print
        "2" -> do
            rid <- promptInt64 "Resource ID"
            tid <- promptInt64 "Tag ID"
            okR <- ensureExists "Resource" (resourceExists conn rid)
            okT <- ensureExists "Tag" (tagExists conn tid)
            when (okR && okT) $ do
                addResourceTag conn (fromIntegral rid) (fromIntegral tid)
                putStrLn "Tag added to resource"
        "3" -> do
            rid <- promptInt64 "Resource ID"
            tid <- promptInt64 "Tag ID"
            okR <- ensureExists "Resource" (resourceExists conn rid)
            okT <- ensureExists "Tag" (tagExists conn tid)
            when (okR && okT) $ do
                deleteResourceTag conn (fromIntegral rid) (fromIntegral tid)
                putStrLn "Tag removed from resource"
        "0" -> return ()
        _ -> putStrLn "Invalid choice"
