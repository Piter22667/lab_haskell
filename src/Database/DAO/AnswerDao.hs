{-# LANGUAGE OverloadedStrings #-}


module Database.DAO.AnswerDao where

import Database.PostgreSQL.Simple
import Database.Entity
import Database.DAO.QuestionDao (getQuestionById)
import qualified Data.Text as T
import Data.Maybe (listToMaybe)
import Data.Time.LocalTime (LocalTime)

getAllAnswers :: Connection -> IO [Answer]
getAllAnswers conn = 
    query_ conn "SELECT id, question_id, teacher_id, answer_text, answer_date FROM answers"

getAnswerById :: Connection -> Int -> IO (Maybe Answer)
getAnswerById conn aid = do
    result <- query conn 
        "SELECT id, question_id, teacher_id, answer_text, answer_date FROM answers WHERE id = ?" 
        (Only aid)
    return $ listToMaybe result

getAnswersByQuestionId :: Connection -> Int -> IO [Answer]
getAnswersByQuestionId conn questionId = 
    query conn
        "SELECT id, question_id, teacher_id, answer_text, answer_date FROM answers WHERE question_id = ?"
        (Only questionId)

getAnswersByTeacherId :: Connection -> Int -> IO [Answer]
getAnswersByTeacherId conn teacherId = 
    query conn
        "SELECT id, question_id, teacher_id, answer_text, answer_date FROM answers WHERE teacher_id = ?"
        (Only teacherId)

checkTeacherQuestionAccess :: Connection -> Int -> Int -> IO Bool
checkTeacherQuestionAccess conn teacherId questionId = do
    result <- query conn
        "SELECT COUNT(*) FROM questions q \
        \JOIN topic_teachers tt ON q.topic_id = tt.topic_id \
        \WHERE q.id = ? AND tt.teacher_id = ?"
        (questionId, teacherId) :: IO [Only Int]
    case result of
        [Only count] -> return (count > 0)
        _ -> return False


-- Helper для перевірки доступу викладача до теми
checkTeacherTopicAccess :: Connection -> Int -> Int -> IO Bool
checkTeacherTopicAccess conn teacherId topicId = do
    result <- query conn
        "SELECT COUNT(*) FROM topic_teachers WHERE teacher_id = ? AND topic_id = ?"
        (teacherId, topicId) :: IO [Only Int]
    case result of
        [Only count] -> return (count > 0)
        _ -> return False

createAnswer :: Connection -> Int -> Int -> T.Text -> IO (Either String Int)
createAnswer conn questionId teacherId answerText = do
    -- Перевіряємо, чи існує питання
    maybeQuestion <- getQuestionById conn questionId
    case maybeQuestion of
        Nothing -> return $ Left $ "Питання #" ++ show questionId ++ " не існує"
        Just _ -> do
            -- Перевіряємо, чи викладач призначений до теми питання
            hasAccess <- checkTeacherQuestionAccess conn teacherId questionId
            if hasAccess
                then do
                    [Only newId] <- query conn
                        "INSERT INTO answers (question_id, teacher_id, answer_text) VALUES (?, ?, ?) RETURNING id"
                        (questionId, teacherId, answerText) 
                        :: IO [Only Int]
                    return $ Right newId
                else return $ Left $ "Викладач #" ++ show teacherId ++ " не призначений до теми цього питання"

updateAnswer :: Connection -> Int -> T.Text -> IO (Maybe Answer)
updateAnswer conn aid answerText = do
    maybeAnswer <- getAnswerById conn aid
    case maybeAnswer of
        Nothing -> return Nothing
        Just _ -> do
            _ <- execute conn
                "UPDATE answers SET answer_text = ? WHERE id = ?"
                (answerText, aid)
            getAnswerById conn aid

deleteAnswer :: Connection -> Int -> IO (Maybe Answer)
deleteAnswer conn aid = do
    maybeAnswer <- getAnswerById conn aid
    case maybeAnswer of
        Nothing -> return Nothing
        Just answer -> do
            _ <- execute conn "DELETE FROM answers WHERE id = ?" (Only aid)
            return (Just answer)