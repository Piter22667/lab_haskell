module Database.Entity where

import qualified Data.Text as T
import Data.Time (Day, LocalTime)
import Database.PostgreSQL.Simple.FromRow
import Database.PostgreSQL.Simple.ToRow
import Database.PostgreSQL.Simple.ToField

-- Student entity

data Student = Student
    { studentId :: Maybe Int,
      studentName :: T.Text,
      studentGroup :: T.Text,
      studentEmail :: T.Text
    } deriving (Show, Eq)

instance FromRow Student where
    fromRow = Student <$> field <*> field <*> field <*> field

instance ToRow Student where
    toRow (Student _ name grp email) = [toField name, toField grp, toField email]

-- Teacher entity

data Teacher = Teacher
    { teacherId :: Maybe Int,
      teacherName :: T.Text,
      teacherPosition :: Maybe T.Text,
      teacherEmail :: T.Text
    } deriving (Show, Eq)

instance FromRow Teacher where
    fromRow = Teacher <$> field <*> field <*> field <*> field

instance ToRow Teacher where
    toRow (Teacher _ name pos email) = [toField name, toField pos, toField email]

-- Topic for courses

data Topic = Topic
    { topicId :: Maybe Int,
      topicTitle :: T.Text,
      topicDescription :: Maybe T.Text
    } deriving (Show, Eq)

instance FromRow Topic where
    fromRow = Topic <$> field <*> field <*> field

instance ToRow Topic where
    toRow (Topic _ title description) = [toField title, toField description]

-- Schedule entity

data Schedule = Schedule
    { scheduleId :: Maybe Int,
      scheduleTopicId :: Int,
      scheduleMeetingDateTime :: LocalTime
    } deriving (Show, Eq)

instance FromRow Schedule where
    fromRow = Schedule <$> field <*> field <*> field

instance ToRow Schedule where
    toRow (Schedule _ topicId meetingDateTime) =
         [toField topicId, toField meetingDateTime]

-- Task entity

data Task = Task
    { taskId :: Maybe Int
    , taskTopicId :: Int
    , taskDescription :: T.Text
    , taskDeadline :: Maybe Day
    , taskCompleted :: Bool
    } deriving (Show, Eq)

instance FromRow Task where
    fromRow = Task <$> field <*> field <*> field <*> field <*> field

instance ToRow Task where
    toRow (Task _ topicId' desc deadline completed) = 
        [toField topicId', toField desc, toField deadline, toField completed]

-- Material entity

data Material = Material
    { materialId :: Maybe Int
    , materialTopicId :: Int
    , materialTitle :: T.Text
    , materialUrl :: Maybe T.Text
    , materialDescription :: Maybe T.Text
    } deriving (Show, Eq)

instance FromRow Material where
    fromRow = Material <$> field <*> field <*> field <*> field <*> field

instance ToRow Material where
    toRow (Material _ topicId' title url desc) = 
        [toField topicId', toField title, toField url, toField desc]

-- Question entity

data Question = Question
    { questionId :: Maybe Int
    , questionTopicId :: Int
    , questionStudentId :: Int
    , questionText :: T.Text
    , questionDate :: Maybe LocalTime
    } deriving (Show, Eq)

instance FromRow Question where
    fromRow = Question <$> field <*> field <*> field <*> field <*> field

instance ToRow Question where
    toRow (Question _ topicId studentId text _) = 
        [toField topicId, toField studentId, toField text]

-- Answer entity

data Answer = Answer
    { answerId :: Maybe Int
    , answerQuestionId :: Int
    , answerTeacherId :: Int
    , answerText :: T.Text
    , answerDate :: Maybe LocalTime
    } deriving (Show, Eq)

instance FromRow Answer where
    fromRow = Answer <$> field <*> field <*> field <*> field <*> field

instance ToRow Answer where
    toRow (Answer _ questionId teacherId text _) = 
        [toField questionId, toField teacherId, toField text]


-- Typeclass for database entities

class Entity a where
    tableName :: a -> String
    entityName :: a -> String

instance Entity Student where
    tableName _ = "students"
    entityName _ = "student"

instance Entity Teacher where
    tableName _ = "teachers"
    entityName _ = "teacher"

instance Entity Topic where
    tableName _ = "topics"
    entityName _ = "topic"

instance Entity Schedule where
    tableName _ = "schedule"
    entityName _ = "schedule"

instance Entity Task where
    tableName _ = "tasks"
    entityName _ = "task"

instance Entity Material where
    tableName _ = "materials"
    entityName _ = "material"

instance Entity Question where
    tableName _ = "questions"
    entityName _ = "question"

instance Entity Answer where
    tableName _ = "answers"
    entityName _ = "answer"


-- TYPECLASS: Identifiable (Getters for IDs)

class Identifiable a where
    getId :: a -> Maybe Int

instance Identifiable Student where
    getId = studentId

instance Identifiable Teacher where
    getId = teacherId

instance Identifiable Topic where
    getId = topicId

instance Identifiable Schedule where
    getId = scheduleId

instance Identifiable Task where
    getId = taskId

instance Identifiable Material where
    getId = materialId

instance Identifiable Question where
    getId = questionId

instance Identifiable Answer where
    getId = answerId