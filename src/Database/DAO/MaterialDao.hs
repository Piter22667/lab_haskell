{-# LANGUAGE OverloadedStrings #-}

module Database.DAO.MaterialDao where

import Database.PostgreSQL.Simple
import Database.DAO.TopicDao (getTopicById)
import Database.Entity
import qualified Data.Text as T
import Data.Maybe (listToMaybe)
import Data.Time.Calendar (Day)

getAllMaterials :: Connection -> IO [Material]
getAllMaterials conn = 
    query_ conn "SELECT id, topic_id, title, url, description FROM materials"

getMaterialById :: Connection -> Int -> IO (Maybe Material)
getMaterialById conn mid = do
    result <- query conn 
        "SELECT id, topic_id, title, url, description FROM materials WHERE id = ?"
        (Only mid)
    return $ listToMaybe result

getMaterialsByTopicId :: Connection -> Int -> IO [Material]
getMaterialsByTopicId conn topicId = do
    query conn 
        "SELECT id, topic_id, title, url, description FROM materials WHERE topic_id = ?"
        (Only topicId)

createMaterial :: Connection -> Int -> T.Text -> T.Text -> T.Text -> IO (Maybe Int)
createMaterial conn topicId title url description = do
    maybeTopic <- getTopicById conn topicId
    case maybeTopic of
        Nothing -> return Nothing
        Just _ -> do
            [Only newId] <- query conn
                "INSERT INTO materials (topic_id, title, url, description) VALUES (?, ?, ?, ?) RETURNING id"
                (topicId, title, url, description) 
                :: IO [Only Int]
            return (Just newId)

updateMaterial :: Connection -> Int -> T.Text -> T.Text -> T.Text -> IO (Maybe Material)
updateMaterial conn mid title url description = do
    maybeMaterial <- getMaterialById conn mid
    case maybeMaterial of
        Nothing -> return Nothing
        Just _ -> do
            _ <- execute conn
                "UPDATE materials SET title = ?, url = ?, description = ? WHERE id = ?"
                (title, url, description, mid)
            getMaterialById conn mid

markMaterialCompleted :: Connection -> Int -> Bool -> IO (Maybe Material)
markMaterialCompleted conn mid completed = do
    maybeMaterial <- getMaterialById conn mid
    case maybeMaterial of
        Nothing -> return Nothing
        Just _ -> do
            _ <- execute conn
                "UPDATE materials SET completed = ? WHERE id = ?"
                (completed, mid)
            getMaterialById conn mid

deleteMaterial :: Connection -> Int -> IO (Maybe Material)
deleteMaterial conn mid = do
    maybeMaterial <- getMaterialById conn mid
    case maybeMaterial of
        Nothing -> return Nothing
        Just material -> do
            _ <- execute conn "DELETE FROM materials WHERE id = ?" (Only mid)
            return (Just material)