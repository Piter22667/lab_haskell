{-# LANGUAGE OverloadedStrings #-}

module Database.DAO.QuestionDao where

import Database.PostgreSQL.Simple
import Database.Entity
import Database.DAO.TopicDao (getTopicById)
import qualified Data.Text as T
import Data.Maybe (listToMaybe)

getAllQuestions :: Connection -> IO [Question]
getAllQuestions conn = 
    query_ conn "SELECT id, topic_id, student_id, question_text, question_date FROM questions"

getQuestionById :: Connection -> Int -> IO (Maybe Question)
getQuestionById conn qid = do
    result <- query conn 
        "SELECT id, topic_id, student_id, question_text, question_date FROM questions WHERE id = ?" 
        (Only qid)
    return $ listToMaybe result

-- READ: Отримати всі питання за ID теми
getQuestionsByTopicId :: Connection -> Int -> IO [Question]
getQuestionsByTopicId conn topicId = 
    query conn
        "SELECT id, topic_id, student_id, question_text, question_date FROM questions WHERE topic_id = ?"
        (Only topicId)

-- READ: Отримати всі питання студента
getQuestionsByStudentId :: Connection -> Int -> IO [Question]
getQuestionsByStudentId conn studentId = 
    query conn
        "SELECT id, topic_id, student_id, question_text, question_date FROM questions WHERE student_id = ?"
        (Only studentId)



-- HELPER для перевірки, чи студент призначений до теми
checkStudentTopicAccess :: Connection -> Int -> Int -> IO Bool
checkStudentTopicAccess conn studentId topicId = do
    result <- query conn
        "SELECT COUNT(*) FROM topic_students WHERE student_id = ? AND topic_id = ?"
        (studentId, topicId) :: IO [Only Int]
    case result of
        [Only count] -> return (count > 0)
        _ -> return False          

createQuestion :: Connection -> Int -> Int -> T.Text -> IO (Either String Int)
createQuestion conn topicId studentId questionText = do
    -- Перевіряємо, чи існує тема
    maybeTopic <- getTopicById conn topicId
    case maybeTopic of
        Nothing -> return $ Left $ "Тема #" ++ show topicId ++ " не існує"
        Just _ -> do
            -- Перевіряємо, чи студент призначений до теми
            hasAccess <- checkStudentTopicAccess conn studentId topicId
            if hasAccess
                then do
                    [Only newId] <- query conn
                        "INSERT INTO questions (topic_id, student_id, question_text) VALUES (?, ?, ?) RETURNING id"
                        (topicId, studentId, questionText) 
                        :: IO [Only Int]
                    return $ Right newId
                else return $ Left $ "Студент #" ++ show studentId ++ " не призначений до теми #" ++ show topicId

updateQuestion :: Connection -> Int -> Int -> Int -> T.Text -> IO (Either String Question)
updateQuestion conn qid topicId studentId questionText = do
    -- Перевіряємо, чи існує питання
    maybeQuestion <- getQuestionById conn qid
    case maybeQuestion of
        Nothing -> return $ Left $ "Питання #" ++ show qid ++ " не існує"
        Just _ -> do
            -- Перевіряємо, чи існує тема
            maybeTopic <- getTopicById conn topicId
            case maybeTopic of
                Nothing -> return $ Left $ "Тема #" ++ show topicId ++ " не існує"
                Just _ -> do
                    -- Перевіряємо доступ студента до теми
                    hasAccess <- checkStudentTopicAccess conn studentId topicId
                    if hasAccess
                        then do
                            _ <- execute conn
                                "UPDATE questions SET topic_id = ?, student_id = ?, question_text = ? WHERE id = ?"
                                (topicId, studentId, questionText, qid)
                            maybeUpdated <- getQuestionById conn qid
                            case maybeUpdated of
                                Just updated -> return $ Right updated
                                Nothing -> return $ Left "Помилка при оновленні питання"
                        else return $ Left $ "Студент #" ++ show studentId ++ " не призначений до теми #" ++ show topicId

deleteQuestion :: Connection -> Int -> IO (Maybe Question)
deleteQuestion conn qid = do
    maybeQuestion <- getQuestionById conn qid
    case maybeQuestion of
        Nothing -> return Nothing  
        Just question -> do
            _ <- execute conn "DELETE FROM questions WHERE id = ?" (Only qid)
            return (Just question)