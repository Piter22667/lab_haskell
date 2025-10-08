{-# LANGUAGE OverloadedStrings #-}

module Database.DAO.TeacherDao where

import Database.PostgreSQL.Simple
import Database.Entity
import qualified Data.Text as T
import Data.Maybe (listToMaybe)
import Database.EntityResponses

getAllTeachers :: Connection -> IO [Teacher]
getAllTeachers conn = 
    query_ conn "SELECT id, name, position, email FROM teachers"

getTeacherById :: Connection -> Int -> IO (Maybe Teacher)
getTeacherById conn tid = do
    result <- query conn 
        "SELECT id, name, position, email FROM teachers WHERE id = ?" 
        (Only tid)
    case listToMaybe result of
        Just teacher -> return (Just teacher)
        Nothing -> do
            let teacherType = Teacher Nothing "" Nothing ""  -- тільки для отримання типу
            entityNotFoundResponseById teacherType tid
            return Nothing

createTeacher :: Connection -> T.Text -> Maybe T.Text -> T.Text -> IO Int
createTeacher conn name position email = do
    [Only newId] <- query conn
        "INSERT INTO teachers (name, position, email) VALUES (?, ?, ?) RETURNING id"
        (name, position, email) :: IO [Only Int]
    let newTeacher = Teacher (Just newId) name position email
    entityCreatedResponse newTeacher
    return newId

updateTeacher :: Connection -> Int -> T.Text -> Maybe T.Text -> T.Text -> IO (Maybe Teacher)
updateTeacher conn tid name position email = do
    maybeTeacher <- getTeacherById conn tid
    case maybeTeacher of
        Nothing -> return Nothing  
        Just _ -> do
            _ <- execute conn
                "UPDATE teachers SET name = ?, position = ?, email = ? WHERE id = ?"
                (name, position, email, tid)
            getTeacherById conn tid  

deleteTeacher :: Connection -> Int -> IO (Maybe Teacher)
deleteTeacher conn tid = do
    maybeTeacher <- getTeacherById conn tid
    case maybeTeacher of
        Nothing -> return Nothing
        Just teacher -> do
            _ <- execute conn "DELETE FROM teachers WHERE id = ?" (Only tid)
            return (Just teacher)  -- Повертаємо дані перед видаленням