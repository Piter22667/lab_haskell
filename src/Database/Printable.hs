{-# LANGUAGE OverloadedStrings #-}


module Database.Printable where

import Database.Entity
import qualified Data.Text as T

class Printable a where
  header :: a -> String
  rows  :: a -> String

-- Універсальні функції виводу
printOne :: Printable a => a -> IO ()
printOne x = do
  putStrLn (header x)
  putStrLn (rows x)

printMany :: Printable a => [a] -> IO ()
printMany xs = do
  if null xs 
    then putStrLn "(empty)" 
    else do
      putStrLn (header (head xs))
      mapM_ (putStrLn . rows) xs

-- Instances
instance Printable Student where
  header _ = "ID | Name | Group | Email"
  rows s = unwords
    [ maybe "?" show (studentId s) ++ " |"
    , T.unpack (studentName s) ++ " |"
    , T.unpack (studentGroup s) ++ " |"
    , T.unpack (studentEmail s)
    ]

instance Printable Teacher where
  header _ = "ID | Name | Position | Email"
  rows t = unwords
    [ maybe "?" show (teacherId t) ++ " |"
    , T.unpack (teacherName t) ++ " |"
    , maybe "-" T.unpack (teacherPosition t) ++ " |"
    , T.unpack (teacherEmail t)
    ]

instance Printable Topic where
  header _ = "ID | Title | Description"
  rows topic = unwords
    [ maybe "?" show (topicId topic) ++ " |"
    , T.unpack (topicTitle topic) ++ " |"
    , maybe "-" T.unpack (topicDescription topic)
    ]

instance Printable Question where
  header _ = "ID | Topic | Student | Text"
  rows q = unwords
    [ maybe "?" show (questionId q) ++ " |"
    , show (questionTopicId q) ++ " |"
    , show (questionStudentId q) ++ " |"
    , T.unpack (questionText q)
    ]

instance Printable Answer where
  header _ = "ID | Question | Teacher | Text"
  rows a = unwords
    [ maybe "?" show (answerId a) ++ " |"
    , show (answerQuestionId a) ++ " |"
    , show (answerTeacherId a) ++ " |"
    , T.unpack (answerText a)
    ]

instance Printable Task where
  header _ = "ID | Topic id | Description | Deadline | Completed" 
  rows t = unwords
    [ maybe "?" show (taskId t) ++ " |"
    , show (taskTopicId t) ++ " |"
    , T.unpack (taskDescription t) ++ " |"
    , show (taskDeadline t) ++ " |"
    , show (taskCompleted t)
    ]

