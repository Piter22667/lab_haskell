{-# LANGUAGE OverloadedStrings #-}

module Database.DAO.TaskDao where

import Database.PostgreSQL.Simple
import Database.DAO.TopicDao (getTopicById)
import Database.Entity
import qualified Data.Text as T
import Data.Maybe (listToMaybe)
import Data.Time.Calendar (Day)

getAllTasks :: Connection -> IO [Task]
getAllTasks conn = 
    query_ conn "SELECT id, topic_id, description, deadline, completed FROM tasks"

getTaskById :: Connection -> Int -> IO (Maybe Task)
getTaskById conn tid = do
    result <- query conn 
        "SELECT id, topic_id, description, deadline, completed FROM tasks WHERE id = ?"
        (Only tid)
    return $ listToMaybe result

getTasksByTopicId :: Connection -> Int -> IO [Task]
getTasksByTopicId conn topicId = do
    query conn 
        "SELECT id, topic_id, description, deadline, completed FROM tasks WHERE topic_id = ?"
        (Only topicId)

createTask :: Connection -> Int -> T.Text -> T.Text -> IO (Maybe Int)
createTask conn topicId description deadline = do
    maybeTopic <- getTopicById conn topicId
    case maybeTopic of
        Nothing -> return Nothing
        Just _ -> do
            [Only newId] <- query conn
                "INSERT INTO tasks (topic_id, description, deadline, completed) VALUES (?, ?, ?, FALSE) RETURNING id"
                (topicId, description, deadline) 
                :: IO [Only Int]
            return (Just newId)

updateTask :: Connection -> Int -> T.Text -> Maybe Day -> Bool -> IO (Maybe Task)
updateTask conn tid description deadline completed = do
    maybeTask <- getTaskById conn tid
    case maybeTask of
        Nothing -> return Nothing
        Just _ -> do
            _ <- execute conn
                "UPDATE tasks SET description = ?, deadline = ?, completed = ? WHERE id = ?"
                (description, deadline, completed, tid)
            getTaskById conn tid

markTaskCompleted :: Connection -> Int -> Bool -> IO (Maybe Task)
markTaskCompleted conn tid completed = do
    maybeTask <- getTaskById conn tid
    case maybeTask of
        Nothing -> return Nothing
        Just _ -> do
            _ <- execute conn
                "UPDATE tasks SET completed = ? WHERE id = ?"
                (completed, tid)
            getTaskById conn tid

deleteTask :: Connection -> Int -> IO (Maybe Task)
deleteTask conn tid = do
    maybeTask <- getTaskById conn tid
    case maybeTask of
        Nothing -> return Nothing
        Just task -> do
            _ <- execute conn "DELETE FROM tasks WHERE id = ?" (Only tid)
            return (Just task)