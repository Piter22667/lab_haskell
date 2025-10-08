{-# LANGUAGE OverloadedStrings #-}

module Main where

import Database.Connection
import Database.Entity
import Database.PostgreSQL.Simple
import Database.DAO.StudentDao
import Database.DAO.TeacherDao
import Database.DAO.TopicDao
import Database.DAO.QuestionDao
import Database.DAO.AnswerDao
import Database.AssignmentLogic
import Database.DAO.TaskDao
import Database.Printable
import qualified Data.Text as T
import System.Exit (exitSuccess)
import System.IO (hFlush, stdout)
import Text.Read (readMaybe)
import Data.Monoid (All(getAll))

-- допоміжні функції для вводу

prompt :: String -> IO String
prompt msg = do
    putStr msg
    hFlush stdout
    getLine

promptInt :: String -> IO (Maybe Int)
promptInt msg = readMaybe <$> prompt msg

promptText :: String -> IO T.Text
promptText msg = T.pack <$> prompt msg


main :: IO ()
main = do
    putStrLn "\n"
    putStrLn "   University Service Management System"
    putStrLn "\n"
    
    conn <- getConnection
    putStrLn "Connected to database.\n"
    
    mainMenu conn
    
    closeConnection conn
    putStrLn "\nGoodbye!"


mainMenu :: Connection -> IO ()
mainMenu conn = do
    putStrLn "\n MAIN MENU "
    putStrLn "1. Student Menu"
    putStrLn "2. Teacher Menu"
    putStrLn "3. Management Menu"
    putStrLn "0. Exit"
    putStrLn "-------------------------------"

    choice <- prompt "Choose: "
    putStrLn ""
    
    case choice of
        "1" -> studentMenu conn >> mainMenu conn
        "2" -> teacherMenu conn >> mainMenu conn
        "3" -> managementMenu conn >> mainMenu conn
        "0" -> exitSuccess
        _   -> putStrLn "Invalid choice!" >> mainMenu conn


studentMenu :: Connection -> IO ()
studentMenu conn = do
    putStrLn "\n---------- STUDENT MENU ----------"
    putStrLn "1. View my assigned topics"
    putStrLn "2. Choose a new topic"
    putStrLn "3. View questions and answers by topic"
    putStrLn "4. Ask a question"
    putStrLn "0. Back"
    putStrLn "----------------------------------"
    
    choice <- prompt "Choose: "
    putStrLn ""
    
    case choice of
        "1" -> viewMyTopics conn >> studentMenu conn
        "2" -> chooseTopicStudent conn >> studentMenu conn
        "3" -> viewQuestionsAndAnswers conn >> studentMenu conn
        "4" -> askNewQuestion conn >> studentMenu conn
        "0" -> return ()
        _   -> putStrLn "Invalid choice!" >> studentMenu conn

viewMyTopics :: Connection -> IO ()
viewMyTopics conn = do
    mStudentId <- promptInt "Enter your Student ID: "
    case mStudentId of
        Nothing -> putStrLn "Invalid ID!"
        Just studentId -> do
            maybeStudent <- getStudentById conn studentId
            case maybeStudent of
                Nothing -> return ()
                Just student -> do
                    topics <- getStudentTopics conn studentId
                    if null topics
                        then putStrLn "You are not assigned to any topics."
                        else do
                            putStrLn $ "\n---- TOPICS FOR " ++ T.unpack (studentName student) ++ " ----"
                            printMany topics

chooseTopicStudent :: Connection -> IO ()
chooseTopicStudent conn = do
    mStudentId <- promptInt "Enter your Student ID: "
    case mStudentId of
        Nothing -> putStrLn "Invalid Student ID!"
        Just studentId -> do
            maybeStudent <- getStudentById conn studentId
            case maybeStudent of
                Nothing -> return ()
                Just _ -> do
                    allTopics <- getAllTopics conn
                    if null allTopics
                        then putStrLn "No topics available."
                        else do
                            putStrLn "\n---- ALL TOPICS ----"
                            printMany allTopics
                            
                            mTopicId <- promptInt "\nEnter Topic ID to assign: "
                            case mTopicId of
                                Nothing -> putStrLn "Invalid Topic ID!"
                                Just topicId -> do
                                    result <- assignStudentToTopic conn topicId studentId
                                    case result of
                                        Right _ -> putStrLn "Successfully assigned!"
                                        Left err -> putStrLn $ "Error: " ++ err

viewQuestionsAndAnswers :: Connection -> IO ()
viewQuestionsAndAnswers conn = do
    mStudentId <- promptInt "Enter your Student ID: "
    case mStudentId of
        Nothing -> putStrLn "Invalid Student ID!"
        Just studentId -> do
            maybeStudent <- getStudentById conn studentId
            case maybeStudent of
                Nothing -> return ()
                Just _ -> do
                    topics <- getStudentTopics conn studentId
                    if null topics
                        then putStrLn "You are not assigned to any topics."
                        else do
                            putStrLn "\n---- YOUR TOPICS ----"
                            printMany topics
                            
                            mTopicId <- promptInt "\nEnter Topic ID to view questions: "
                            case mTopicId of
                                Nothing -> putStrLn "Invalid Topic ID!"
                                Just topicId -> do
                                    isAssigned <- checkStudentTopicAccess conn studentId topicId
                                    if not isAssigned
                                        then putStrLn $ "Error: You are not assigned to topic #" ++ show topicId
                                        else do
                                            questions <- getQuestionsByTopicId conn topicId
                                            if null questions
                                                then putStrLn "No questions in this topic yet."
                                                else do
                                                    putStrLn "\n---- QUESTIONS AND ANSWERS ----"
                                                    mapM_ (printQuestionWithAnswers conn) questions

-- Helper to print question with its answers
printQuestionWithAnswers :: Connection -> Question -> IO ()
printQuestionWithAnswers conn question = do
    let qid = maybe "?" show (questionId question)
    putStrLn $ "\n[Question #" ++ qid ++ "]"
    putStrLn $ "Student ID: " ++ show (questionStudentId question)
    putStrLn $ "Text: " ++ T.unpack (questionText question)
    
    case questionId question of
        Nothing -> return ()
        Just qid' -> do
            answers <- getAnswersByQuestionId conn qid'
            if null answers
                then putStrLn "  No answers yet."
                else do
                    putStrLn "  Answers:"
                    mapM_ printAnswerIndented answers

-- Helper to print answer with indentation
printAnswerIndented :: Answer -> IO ()
printAnswerIndented answer = do
    let aid = maybe "?" show (answerId answer)
    putStrLn $ "    [Answer #" ++ aid ++ " by Teacher #" ++ show (answerTeacherId answer) ++ "]"
    putStrLn $ "    " ++ T.unpack (answerText answer)

askNewQuestion :: Connection -> IO ()
askNewQuestion conn = do
    mStudentId <- promptInt "Enter your Student ID: "
    case mStudentId of
        Nothing -> putStrLn "Invalid Student ID!"
        Just studentId -> do
            maybeStudent <- getStudentById conn studentId
            case maybeStudent of
                Nothing -> return ()
                Just _ -> do
                    topics <- getStudentTopics conn studentId
                    if null topics
                        then putStrLn "You are not assigned to any topics."
                        else do
                            putStrLn "\n---- YOUR TOPICS ----"
                            printMany topics
                            
                            mTopicId <- promptInt "\nEnter Topic ID for your question: "
                            case mTopicId of
                                Nothing -> putStrLn "Invalid Topic ID!"
                                Just topicId -> do
                                    isAssigned <- checkStudentTopicAccess conn studentId topicId
                                    if not isAssigned
                                        then putStrLn $ "Error: You are not assigned to topic #" ++ show topicId
                                        else do
                                            questionText <- promptText "Enter your question: "
                                            if T.null questionText
                                                then putStrLn "Question cannot be empty!"
                                                else do
                                                    result <- createQuestion conn topicId studentId questionText
                                                    case result of
                                                        Right qid -> putStrLn $ "Question created with ID: " ++ show qid
                                                        Left err -> putStrLn $ "Error: " ++ err


teacherMenu :: Connection -> IO ()
teacherMenu conn = do
    putStrLn "\n---------- TEACHER MENU ----------"
    putStrLn "1. View my assigned topics"
    putStrLn "2. Choose a new topic"
    putStrLn "3. View questions by topic"
    putStrLn "4. Answer a question"
    putStrLn "0. Back"
    putStrLn "----------------------------------"
    
    choice <- prompt "Choose: "
    putStrLn ""
    
    case choice of
        "1" -> viewMyTeacherTopics conn >> teacherMenu conn
        "2" -> chooseTopicTeacher conn >> teacherMenu conn
        "3" -> viewQuestionsForTeacher conn >> teacherMenu conn
        "4" -> answerQuestion conn >> teacherMenu conn
        "0" -> return ()
        _   -> putStrLn "Invalid choice!" >> teacherMenu conn

viewMyTeacherTopics :: Connection -> IO ()
viewMyTeacherTopics conn = do
    mTeacherId <- promptInt "Enter your Teacher ID: "
    case mTeacherId of
        Nothing -> putStrLn "Invalid ID!"
        Just teacherId -> do
            maybeTeacher <- getTeacherById conn teacherId
            case maybeTeacher of
                Nothing -> return ()
                Just teacher -> do
                    topics <- getTeacherTopics conn teacherId
                    if null topics
                        then putStrLn "You are not assigned to any topics."
                        else do
                            putStrLn $ "\n---- TOPICS FOR " ++ T.unpack (teacherName teacher) ++ " ----"
                            printMany topics

chooseTopicTeacher :: Connection -> IO ()
chooseTopicTeacher conn = do
    mTeacherId <- promptInt "Enter your Teacher ID: "
    case mTeacherId of
        Nothing -> putStrLn "Invalid Teacher ID!"
        Just teacherId -> do
            maybeTeacher <- getTeacherById conn teacherId
            case maybeTeacher of
                Nothing -> return ()
                Just _ -> do
                    allTopics <- getAllTopics conn
                    if null allTopics
                        then putStrLn "No topics available."
                        else do
                            putStrLn "\n---- ALL TOPICS ----"
                            printMany allTopics
                            
                            mTopicId <- promptInt "\nEnter Topic ID to assign: "
                            case mTopicId of
                                Nothing -> putStrLn "Invalid Topic ID!"
                                Just topicId -> do
                                    result <- assignTeacherToTopic conn topicId teacherId
                                    case result of
                                        Right _ -> putStrLn "Successfully assigned!"
                                        Left err -> putStrLn $ "Error: " ++ err

viewQuestionsForTeacher :: Connection -> IO ()
viewQuestionsForTeacher conn = do
    mTeacherId <- promptInt "Enter your Teacher ID: "
    case mTeacherId of
        Nothing -> putStrLn "Invalid Teacher ID!"
        Just teacherId -> do
            maybeTeacher <- getTeacherById conn teacherId
            case maybeTeacher of
                Nothing -> return ()
                Just _ -> do
                    topics <- getTeacherTopics conn teacherId
                    if null topics
                        then putStrLn "You are not assigned to any topics."
                        else do
                            putStrLn "\n---- YOUR TOPICS ----"
                            printMany topics
                            
                            mTopicId <- promptInt "\nEnter Topic ID to view questions: "
                            case mTopicId of
                                Nothing -> putStrLn "Invalid Topic ID!"
                                Just topicId -> do
                                    questions <- getQuestionsByTopicId conn topicId
                                    if null questions
                                        then putStrLn "No questions in this topic yet."
                                        else do
                                            putStrLn "\n---- QUESTIONS ----"
                                            mapM_ (printQuestionWithAnswersForTeacher conn) questions

-- Helper для виводу питання з відповідями (для викладача)
printQuestionWithAnswersForTeacher :: Connection -> Question -> IO ()
printQuestionWithAnswersForTeacher conn question = do
    let qid = maybe "?" show (questionId question)
    putStrLn $ "\n[Question #" ++ qid ++ "]"
    putStrLn $ "Student ID: " ++ show (questionStudentId question)
    putStrLn $ "Text: " ++ T.unpack (questionText question)
    
    case questionId question of
        Nothing -> return ()
        Just qid' -> do
            answers <- getAnswersByQuestionId conn qid'
            if null answers
                then putStrLn "  No answers yet."
                else do
                    putStrLn "  Answers:"
                    mapM_ printAnswerIndented answers

answerQuestion :: Connection -> IO ()
answerQuestion conn = do
    mTeacherId <- promptInt "Enter your Teacher ID: "
    case mTeacherId of
        Nothing -> putStrLn "Invalid Teacher ID!"
        Just teacherId -> do
            maybeTeacher <- getTeacherById conn teacherId
            case maybeTeacher of
                Nothing -> return ()
                Just _ -> do
                    topics <- getTeacherTopics conn teacherId
                    if null topics
                        then putStrLn "You are not assigned to any topics."
                        else do
                            putStrLn "\n---- YOUR TOPICS ----"
                            printMany topics
                            
                            mTopicId <- promptInt "\nEnter Topic ID: "
                            case mTopicId of
                                Nothing -> putStrLn "Invalid Topic ID!"
                                Just topicId -> do
                                    questions <- getQuestionsByTopicId conn topicId
                                    if null questions
                                        then putStrLn "No questions in this topic."
                                        else do
                                            putStrLn "\n---- QUESTIONS ----"
                                            mapM_ printQuestionShort questions
                                            
                                            mQuestionId <- promptInt "\nEnter Question ID to answer: "
                                            case mQuestionId of
                                                Nothing -> putStrLn "Invalid Question ID!"
                                                Just questionId -> do
                                                    answerText <- promptText "Enter your answer: "
                                                    if T.null answerText
                                                        then putStrLn "Answer cannot be empty!"
                                                        else do
                                                            result <- createAnswer conn questionId teacherId answerText
                                                            case result of
                                                                Right aid -> putStrLn $ "Answer created with ID: " ++ show aid
                                                                Left err -> putStrLn $ "Error: " ++ err

-- Helper для короткого виводу тексту запитання
printQuestionShort :: Question -> IO ()
printQuestionShort question = do
    let qid = maybe "?" show (questionId question)
    putStrLn $ "[#" ++ qid ++ "] " ++ T.unpack (questionText question)


managementMenu :: Connection -> IO ()
managementMenu conn = do
    putStrLn "\n---------- MANAGEMENT MENU ----------"
    putStrLn "1. Add new student"
    putStrLn "2. Add new teacher"
    putStrLn "3. Update student info"
    putStrLn "4. Update teacher info"
    putStrLn "5. Add new topic"
    putStrLn "6. Add new task"
    putStrLn "7. Delete student"
    putStrLn "8. Delete teacher"
    putStrLn "9. Delete topic"
    putStrLn "10. Delete task"
    putStrLn "11. View all students"
    putStrLn "12. View all teachers"
    putStrLn "0. Back"
    putStrLn "-------------------------------------"
    
    choice <- prompt "Choose: "
    putStrLn ""
    
    case choice of
        "1"  -> addNewStudent conn >> managementMenu conn
        "2"  -> addNewTeacher conn >> managementMenu conn
        "3"  -> updateStudentInfo conn >> managementMenu conn
        "4"  -> updateTeacherInfo conn >> managementMenu conn
        "5"  -> addNewTopic conn >> managementMenu conn
        "6"  -> addNewTask conn >> managementMenu conn
        "7"  -> deleteStudentById conn >> managementMenu conn
        "8"  -> deleteTeacherById conn >> managementMenu conn
        "9"  -> deleteTopicById conn >> managementMenu conn
        "10" -> deleteTaskById conn >> managementMenu conn
        "11" -> viewAllStudents conn >> managementMenu conn
        "12" -> viewAllTeachers conn >> managementMenu conn
        "0"  -> return ()
        _    -> putStrLn "Invalid choice!" >> managementMenu conn

viewAllStudents :: Connection -> IO ()
viewAllStudents conn = do
    students <- getAllStudents conn
    if null students
        then putStrLn "No students in database."
        else do
            putStrLn "\n---- ALL STUDENTS ----"
            printMany students

viewAllTeachers :: Connection -> IO ()
viewAllTeachers conn = do
    teachers <- getAllTeachers conn
    if null teachers
        then putStrLn "No teachers in database."
        else do
            putStrLn "\n---- ALL TEACHERS ----"
            printMany teachers            

addNewStudent :: Connection -> IO ()
addNewStudent conn = do
    name <- promptText "Enter student name: "
    if T.null name
        then putStrLn "Name cannot be empty!"
        else do
            group <- promptText "Enter student group: "
            if T.null group
                then putStrLn "Group cannot be empty!"
                else do
                    email <- promptText "Enter student email: "
                    if T.null email
                        then putStrLn "Email cannot be empty!"
                        else do
                            _ <- createStudent conn name group email
                            return ()

addNewTeacher :: Connection -> IO ()
addNewTeacher conn = do
    name <- promptText "Enter teacher name: "
    if T.null name
        then putStrLn "Name cannot be empty!"
        else do
            positionInput <- prompt "Enter teacher position (or press Enter to skip): "
            let position = if null positionInput then Nothing else Just (T.pack positionInput)
            
            email <- promptText "Enter teacher email: "
            if T.null email
                then putStrLn "Email cannot be empty!"
                else do
                    _ <- createTeacher conn name position email
                    return ()

updateStudentInfo :: Connection -> IO ()
updateStudentInfo conn = do
    students <- getAllStudents conn
    if null students
        then putStrLn "No students in database."
        else do
            putStrLn "\n---- ALL STUDENTS ----"
            printMany students
            
            mStudentId <- promptInt "\nEnter Student ID to update: "
            case mStudentId of
                Nothing -> putStrLn "Invalid Student ID!"
                Just studentId -> do
                    maybeStudent <- getStudentById conn studentId
                    case maybeStudent of
                        Nothing -> return ()
                        Just student -> do
                            putStrLn $ "\nCurrent info: " ++ T.unpack (studentName student) 
                                ++ " | " ++ T.unpack (studentGroup student) 
                                ++ " | " ++ T.unpack (studentEmail student)

                            nameInput <- prompt "Enter new name: "
                            let name = if null nameInput then studentName student else T.pack nameInput

                            groupInput <- prompt "Enter new group: "
                            let group = if null groupInput then studentGroup student else T.pack groupInput

                            emailInput <- prompt "Enter new email: "
                            let email = if null emailInput then studentEmail student else T.pack emailInput
                            
                            result <- updateStudent conn studentId name group email
                            case result of
                                Just _ -> putStrLn "Student updated successfully!"
                                Nothing -> putStrLn "Failed to update student."

updateTeacherInfo :: Connection -> IO ()
updateTeacherInfo conn = do
    teachers <- getAllTeachers conn
    if null teachers
        then putStrLn "No teachers in database."
        else do
            putStrLn "\n---- ALL TEACHERS ----"
            printMany teachers
            
            mTeacherId <- promptInt "\nEnter Teacher ID to update: "
            case mTeacherId of
                Nothing -> putStrLn "Invalid Teacher ID!"
                Just teacherId -> do
                    maybeTeacher <- getTeacherById conn teacherId
                    case maybeTeacher of
                        Nothing -> return ()
                        Just teacher -> do
                            putStrLn $ "\nCurrent info: " ++ T.unpack (teacherName teacher) 
                                ++ " | " ++ maybe "-" T.unpack (teacherPosition teacher)
                                ++ " | " ++ T.unpack (teacherEmail teacher)
                            
                            nameInput <- prompt "Enter new name: "
                            let name = if null nameInput then teacherName teacher else T.pack nameInput

                            positionInput <- prompt "Enter new position: "
                            let position = if null positionInput
                                          then teacherPosition teacher
                                          else Just (T.pack positionInput)

                            emailInput <- prompt "Enter new email: "
                            let email = if null emailInput then teacherEmail teacher else T.pack emailInput
                            
                            result <- updateTeacher conn teacherId name position email
                            case result of
                                Just _ -> putStrLn "Teacher updated successfully!"
                                Nothing -> putStrLn "Failed to update teacher."

addNewTopic :: Connection -> IO ()
addNewTopic conn = do
    title <- promptText "Enter topic title: "
    if T.null title
        then putStrLn "Title cannot be empty!"
        else do
            descriptionInput <- prompt "Enter topic description (or press Enter to skip): "
            let description = if null descriptionInput then "" else T.pack descriptionInput
            
            newId <- createTopic conn title description
            putStrLn $ "Topic created with ID: " ++ show newId

addNewTask :: Connection -> IO ()
addNewTask conn = do
    topics <- getAllTopics conn
    if null topics
        then putStrLn "No topics available. Create a topic first."
        else do
            putStrLn "\n---- ALL TOPICS ----"
            printMany topics
            
            mTopicId <- promptInt "\nEnter Topic ID for the task: "
            case mTopicId of
                Nothing -> putStrLn "Invalid Topic ID!"
                Just topicId -> do
                    description <- promptText "Enter task description: "
                    if T.null description
                        then putStrLn "Description cannot be empty!"
                        else do
                            deadline <- promptText "Enter deadline (YYYY-MM-DD): "
                            result <- createTask conn topicId description deadline
                            case result of
                                Just newId -> putStrLn $ "Task created with ID: " ++ show newId
                                Nothing -> putStrLn "Failed to create task. Check if topic exists."

deleteStudentById :: Connection -> IO ()
deleteStudentById conn = do
    students <- getAllStudents conn
    if null students
        then putStrLn "No students in database."
        else do
            putStrLn "\n---- ALL STUDENTS ----"
            printMany students
            
            mStudentId <- promptInt "\nEnter Student ID to delete: "
            case mStudentId of
                Nothing -> putStrLn "Invalid Student ID!"
                Just studentId -> do
                    result <- deleteStudent conn studentId
                    case result of
                        Just _ -> putStrLn "Student deleted successfully!"
                        Nothing -> putStrLn "Student not found."

deleteTeacherById :: Connection -> IO ()
deleteTeacherById conn = do
    teachers <- getAllTeachers conn
    if null teachers
        then putStrLn "No teachers in database."
        else do
            putStrLn "\n---- ALL TEACHERS ----"
            printMany teachers
            
            mTeacherId <- promptInt "\nEnter Teacher ID to delete: "
            case mTeacherId of
                Nothing -> putStrLn "Invalid Teacher ID!"
                Just teacherId -> do
                    result <- deleteTeacher conn teacherId
                    case result of
                        Just _ -> putStrLn "Teacher deleted successfully!"
                        Nothing -> putStrLn "Teacher not found."

deleteTopicById :: Connection -> IO ()
deleteTopicById conn = do
    topics <- getAllTopics conn
    if null topics
        then putStrLn "No topics in database."
        else do
            putStrLn "\n---- ALL TOPICS ----"
            printMany topics
            
            mTopicId <- promptInt "\nEnter Topic ID to delete: "
            case mTopicId of
                Nothing -> putStrLn "Invalid Topic ID!"
                Just topicId -> do
                    result <- deleteTopic conn topicId
                    case result of
                        Just _ -> putStrLn "Topic deleted successfully!"
                        Nothing -> putStrLn "Topic not found."

deleteTaskById :: Connection -> IO ()
deleteTaskById conn = do
    tasks <- getAllTasks conn
    if null tasks
        then putStrLn "No tasks in database."
        else do
            putStrLn "\n---- ALL TASKS ----"
            printMany tasks
            
            mTaskId <- promptInt "\nEnter Task ID to delete: "
            case mTaskId of
                Nothing -> putStrLn "Invalid Task ID!"
                Just taskId -> do
                    result <- deleteTask conn taskId
                    case result of
                        Just _ -> putStrLn "Task deleted successfully!"
                        Nothing -> putStrLn "Task not found."