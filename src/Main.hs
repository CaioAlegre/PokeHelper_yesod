{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TemplateHaskell   #-}
{-# LANGUAGE ViewPatterns      #-}

module Main where

import Control.Monad.Logger (runStdoutLoggingT)
import Database.Persist.Sqlite (createSqlitePool, runMigration, runSqlPool)
import Yesod

import Foundation
import Handlers
import Models

mkYesodDispatch "App" resourcesApp

main :: IO ()
main = runStdoutLoggingT $ do
    pool <- createSqlitePool "pokemmo.sqlite3" 10
    runSqlPool (runMigration migrateAll) pool
    liftIO $ do
        putStrLn "PokeMMO Companion rodando em http://localhost:3000"
        warp 3000 (App pool)