{-# LANGUAGE OverloadedStrings #-}

module Database.DAO.TopicDao where

import Database.PostgreSQL.Simple
import Database.Entity
import qualified Data.Text as T
import Data.Maybe (listToMaybe)

getAllTopics :: Connection -> IO [Topic]
getAllTopics conn = 
    query_ conn "SELECT id, title, description FROM topics"

getTopicById :: Connection -> Int -> IO (Maybe Topic)
getTopicById conn tid = do
    result <- query conn 
        "SELECT id, title, description FROM topics WHERE id = ?"
        (Only tid)
    return $ listToMaybe result

createTopic :: Connection -> T.Text -> T.Text -> IO Int
createTopic conn title description = do
    [Only newId] <- query conn
        "INSERT INTO topics (title, description) VALUES (?, ?) RETURNING id"
        (title, description) 
        :: IO [Only Int]
    return newId


updateTopic :: Connection -> Int -> T.Text -> T.Text -> IO (Maybe Topic)
updateTopic conn tid title description = do
    maybeTopic <- getTopicById conn tid
    case maybeTopic of
        Nothing -> return Nothing  
        Just _ -> do
            _ <- execute conn
                "UPDATE topics SET title = ?, description = ? WHERE id = ?"
                (title, description, tid)
            getTopicById conn tid  -- Повертаємо оновлені дані з БД

deleteTopic :: Connection -> Int -> IO (Maybe Topic)
deleteTopic conn tid = do
    maybeTopic <- getTopicById conn tid
    case maybeTopic of
        Nothing -> return Nothing  
        Just topic -> do
            _ <- execute conn "DELETE FROM topics WHERE id = ?" (Only tid)
            return (Just topic)  -- Повертаємо дані перед видаленням