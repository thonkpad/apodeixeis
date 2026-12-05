-- | PostgreSQL connection helpers for application code.
module Db.Connection
  ( withDbPool,
    withConnection,
  )
where

import Control.Exception (bracket)
import Data.ByteString.Char8 qualified as B8
import Data.Pool (Pool, defaultPoolConfig, destroyAllResources, newPool, withResource)
import Database.PostgreSQL.Simple (Connection, close, connectPostgreSQL)
import System.Environment (getEnv)

-- | Create a PostgreSQL connection pool for the lifetime of an application
-- action, then release its idle connections when that action finishes.
--
-- The connection string is read from the @DATABASE_URL@ environment variable.
-- The pool below keeps idle connections for up to 60 seconds and allows up to
-- 10 connections. Adjust these values to fit the application's concurrency
-- needs and the database server's connection limit.
--
-- Create the pool once at application startup and pass it to the parts of the
-- application that need database access. For example:
--
-- @
-- main = withDbPool $ \\pool ->
--   withConnection pool $ \\conn ->
--     runBeamPostgres conn yourBeamAction
-- @
--
-- Here, @yourBeamAction@ stands for a Beam query or other Beam database
-- action. Import 'runBeamPostgres' from "Database.Beam.Postgres" in the
-- application module. Each request or use case can acquire a connection with
-- 'withConnection'; the pool returns it for reuse after the action completes.
withDbPool :: (Pool Connection -> IO a) -> IO a
withDbPool action = do
  dbUrl <- getEnv "DATABASE_URL"
  let openConnection = connectPostgreSQL (B8.pack dbUrl)
  bracket
    (newPool (defaultPoolConfig openConnection close 60 10))
    destroyAllResources
    action

-- | Borrow a connection from the pool for an action, then return it to the
-- pool for reuse.
withConnection :: Pool Connection -> (Connection -> IO a) -> IO a
withConnection = withResource
