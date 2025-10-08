{-# LANGUAGE OverloadedStrings #-}

module Database.AssignmentLogic where

import Database.DAO.AnswerDao
import Database.DAO.QuestionDao
import Database.DAO.TaskDao
import Database.DAO.StudentDao
import Database.DAO.TeacherDao
import Database.DAO.TopicDao
import Database.Entity
import Database.PostgreSQL.Simple

-- Призначити студента до теми
assignStudentToTopic :: Connection -> Int -> Int -> IO (Either String ())
assignStudentToTopic conn topicId studentId = do
    -- Перевірка існування теми
    maybeTopic <- getTopicById conn topicId
    case maybeTopic of
        Nothing -> return $ Left $ "Topic #" ++ show topicId ++ " does not exist"
        Just _ -> do
            -- Перевірка існування студента
            maybeStudent <- getStudentById conn studentId
            case maybeStudent of
                Nothing -> return $ Left $ "Student #" ++ show studentId ++ " does not exist"
                Just _ -> do
                    -- Перевірка, чи вже призначений
                    result <- query conn
                        "SELECT COUNT(*) FROM topic_students WHERE topic_id = ? AND student_id = ?"
                        (topicId, studentId) :: IO [Only Int]
                    case result of
                        [Only count] | count > 0 -> 
                            return $ Left "Student already assigned to this topic"
                        _ -> do
                            _ <- execute conn
                                "INSERT INTO topic_students (topic_id, student_id) VALUES (?, ?)"
                                (topicId, studentId)
                            return $ Right ()

-- Призначити викладача до теми
assignTeacherToTopic :: Connection -> Int -> Int -> IO (Either String ())
assignTeacherToTopic conn topicId teacherId = do
    maybeTopic <- getTopicById conn topicId
    case maybeTopic of
        Nothing -> return $ Left $ "Topic #" ++ show topicId ++ " does not exist"
        Just _ -> do
            maybeTeacher <- getTeacherById conn teacherId
            case maybeTeacher of
                Nothing -> return $ Left $ "Teacher #" ++ show teacherId ++ " does not exist"
                Just _ -> do
                    result <- query conn
                        "SELECT COUNT(*) FROM topic_teachers WHERE topic_id = ? AND teacher_id = ?"
                        (topicId, teacherId) :: IO [Only Int]
                    case result of
                        [Only count] | count > 0 -> 
                            return $ Left "Teacher already assigned to this topic"
                        _ -> do
                            _ <- execute conn
                                "INSERT INTO topic_teachers (topic_id, teacher_id) VALUES (?, ?)"
                                (topicId, teacherId)
                            return $ Right ()

-- -- Відкріпити студента від теми
-- unassignStudentFromTopic :: Connection -> Int -> Int -> IO Bool
-- unassignStudentFromTopic conn topicId studentId = do
--     n <- execute conn
--         "DELETE FROM topic_students WHERE topic_id = ? AND student_id = ?"
--         (topicId, studentId)
--     return (n > 0)

-- -- Відкріпити викладача від теми
-- unassignTeacherFromTopic :: Connection -> Int -> Int -> IO Bool
-- unassignTeacherFromTopic conn topicId teacherId = do
--     n <- execute conn
--         "DELETE FROM topic_teachers WHERE topic_id = ? AND teacher_id = ?"
--         (topicId, teacherId)
--     return (n > 0)

-- Отримати студентів теми
getTopicStudents :: Connection -> Int -> IO [Student]
getTopicStudents conn topicId = 
    query conn
        "SELECT s.id, s.name, s.student_group, s.email \
        \FROM students s \
        \JOIN topic_students ts ON s.id = ts.student_id \
        \WHERE ts.topic_id = ?"
        (Only topicId)

-- getTopicTeachers :: Connection -> Int -> IO [Teacher]
-- getTopicTeachers conn topicId = 
--     query conn
--         "SELECT t.id, t.name, t.position, t.email \
--         \FROM teachers t \
--         \JOIN topic_teachers tt ON t.id = tt.teacher_id \
--         \WHERE tt.topic_id = ?"
--         (Only topicId)

-- Отримати теми студента
getStudentTopics :: Connection -> Int -> IO [Topic]
getStudentTopics conn studentId = 
    query conn
        "SELECT t.id, t.title, t.description \
        \FROM topics t \
        \JOIN topic_students ts ON t.id = ts.topic_id \
        \WHERE ts.student_id = ?"
        (Only studentId)

-- Отримати теми викладача
getTeacherTopics :: Connection -> Int -> IO [Topic]
getTeacherTopics conn teacherId = 
    query conn
        "SELECT t.id, t.title, t.description \
        \FROM topics t \
        \JOIN topic_teachers tt ON t.id = tt.topic_id \
        \WHERE tt.teacher_id = ?"
        (Only teacherId)