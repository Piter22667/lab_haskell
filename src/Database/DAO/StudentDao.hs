{-# LANGUAGE OverloadedStrings #-}

module Database.DAO.StudentDao where

import Database.PostgreSQL.Simple
import Database.Entity
import qualified Data.Text as T
import Data.Maybe (listToMaybe)
import Database.EntityResponses

getAllStudents :: Connection -> IO [Student]
getAllStudents conn = 
    query_ conn "SELECT id, name, student_group, email FROM students"

getStudentById :: Connection -> Int -> IO (Maybe Student)
getStudentById conn sid = do
    result <- query conn 
        "SELECT id, name, student_group, email FROM students WHERE id = ?" 
        (Only sid)
    case listToMaybe result of
        Just student -> return (Just student)
        Nothing -> do
            let studentType = Student Nothing "" "" ""  
            entityNotFoundResponseById studentType sid
            return Nothing

createStudent :: Connection -> T.Text -> T.Text -> T.Text -> IO Int
createStudent conn name studentGroup email = do
    [Only newId] <- query conn
        "INSERT INTO students (name, student_group, email) VALUES (?, ?, ?) RETURNING id"
        (name, studentGroup, email) 
        :: IO [Only Int]
    let newStudent = Student (Just newId) name studentGroup email
    entityCreatedResponse newStudent
    return newId

updateStudent :: Connection -> Int -> T.Text -> T.Text -> T.Text -> IO (Maybe Student)
updateStudent conn sid name studentGroup email = do
    maybeStudent <- getStudentById conn sid
    case maybeStudent of
        Nothing -> return Nothing  
        Just _ -> do
            _ <- execute conn
                "UPDATE students SET name = ?, student_group = ?, email = ? WHERE id = ?"
                (name, studentGroup, email, sid)
            updatedStudent <- getStudentById conn sid  
            case updatedStudent of
                Nothing -> return Nothing
                Just student -> do
                    entityUpdatedResponse student
                    return (Just student)

deleteStudent :: Connection -> Int -> IO (Maybe Student)
deleteStudent conn sid = do
    maybeStudent <- getStudentById conn sid
    case maybeStudent of
        Nothing -> return Nothing
        Just student -> do
            _ <- execute conn "DELETE FROM students WHERE id = ?" (Only sid)
            entityDeletedResponse student
            return (Just student)