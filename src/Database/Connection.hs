
module Database.Connection 
    (getConnection, closeConnection)
 where

import Database.PostgreSQL.Simple
import System.Environment (lookupEnv)
import Data.Maybe (fromMaybe)

getConnection :: IO Connection
getConnection = do

    host <- fromMaybe "localhost" <$> lookupEnv "DB_HOST"
    user <- fromMaybe "postgres" <$> lookupEnv "DB_USER"
    password <- fromMaybe "postgres" <$> lookupEnv "DB_PASSWORD"
    database <- fromMaybe "university_service" <$> lookupEnv "DB_NAME"
 
    connect defaultConnectInfo
        {
            connectHost = host
        ,   connectUser = user
        ,   connectPassword = password
        ,   connectDatabase = database
        }

closeConnection :: Connection -> IO ()
closeConnection = close