{-# LANGUAGE OverloadedStrings #-}


module Database.EntityResponses where

import Database.Entity

entityCreatedResponse :: (Entity a, Identifiable a) => a -> IO ()
entityCreatedResponse entity = case getId entity of
    Just id' -> putStrLn $ "Created " ++ entityName entity ++ " with ID: " ++ show id'
    Nothing  -> putStrLn $ "Failed to create " ++ entityName entity

entityUpdatedResponse :: (Entity a, Identifiable a) => a -> IO ()
entityUpdatedResponse entity = case getId entity of
    Just id' -> putStrLn $ "Updated " ++ entityName entity ++ " with ID: " ++ show id'
    Nothing  -> putStrLn $ "Failed to update " ++ entityName entity

entityDeletedResponse :: (Entity a, Identifiable a) => a -> IO ()
entityDeletedResponse entity = case getId entity of
    Just id' -> putStrLn $ "Deleted " ++ entityName entity ++ " with ID: " ++ show id'
    Nothing  -> putStrLn $ "Failed to delete " ++ entityName entity

entityNotFoundResponseById :: Entity a => a -> Int -> IO ()
entityNotFoundResponseById entityType id' = 
    putStrLn $ entityName entityType ++ " with ID: " ++ show id' ++ " not found."
