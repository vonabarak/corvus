{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}

module Corvus.Database
  ( DatabaseEngine (..)
  , DatabaseConfig (..)
  , DatabaseRuntimeInfo (..)
  , SchemaMigrationDecision (..)
  , SchemaMigrationError (..)
  , SchemaMigrationResult (..)
  , currentSchemaVersion
  , defaultDatabase
  , parseDatabase
  , createDatabasePool
  , decideSchemaMigration
  , readSchemaVersion
  , runDatabaseMigrations
  , runDatabaseMigrationsWith
  , renderSchemaMigrationError
  , writeSchemaVersion
  , databaseEngineLabel
  , databaseEngineId
  , getDatabaseRuntimeInfo
  , unknownDatabaseRuntimeInfo
  , readSqliteHeaderVersion
  , sqliteVersionNumberFromText
  , warnIfSqliteHeaderVersionMismatch
  )
where

import Control.Exception (SomeException, throwIO, try)
#if defined(WITH_SQLITE)
import Control.Exception (bracket)
import Control.Monad (when)
import Control.Monad.Logger (logWarnN)
#endif
import Control.Monad.Catch (throwM)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Control.Monad.Logger (LoggingT)
import Corvus.Database.Migration
import qualified Corvus.Database.Migrations as Migrations
import Corvus.Model (migrateAll)
import qualified Data.ByteString as BS
import Data.Char (isAlphaNum, isAsciiLower, isAsciiUpper, isDigit)
import Data.Either (fromRight)
import Data.Pool (Pool)
import Data.Text (Text)
import qualified Data.Text as T
import Database.Persist (PersistValue (..))
import Database.Persist.Sql (Single (..), SqlBackend, rawExecute, rawSql, runMigration, runSqlPool, showMigration)
#if defined(WITH_POSTGRESQL)
import Data.ByteString.Char8 (pack)
import Database.Persist.Postgresql (createPostgresqlPool)
#endif
#if defined(WITH_SQLITE)
import qualified Database.Sqlite as Sqlite
import Database.Persist.Sqlite (createSqlitePool)
import System.Directory (createDirectoryIfMissing, getHomeDirectory)
import System.Environment (lookupEnv)
import System.FilePath (takeDirectory, (</>))
#endif
import Control.Monad.Trans.Reader (ReaderT)
import System.Directory (doesFileExist)
import System.IO (IOMode (ReadMode), withBinaryFile)

currentSchemaVersion :: Int
-- Bump whenever 'migrateAll' gains a persistent-schema change. Version 2
-- adds the VM and template-VM TPM flags. Version 3 makes
-- drive.disk_image_id nullable to represent a CD-ROM drive with no
-- media (ejected tray). Version 4 adds daemon-owned VM lifecycle fence
-- tokens for cold-start/reset races.
currentSchemaVersion = 17

data DatabaseConfig = DatabaseConfig
  { dcEngine :: !DatabaseEngine
  , dcValue :: !String
  }
  deriving stock (Eq, Show)

data DatabaseRuntimeInfo = DatabaseRuntimeInfo
  { driBackend :: !Text
  , driVersion :: !Text
  }
  deriving stock (Eq, Show)

data SchemaMigrationDecision
  = SchemaMigrationNotNeeded
  | SchemaMigrationNeeded
  | SchemaMigrationRefusedNewer
  deriving stock (Eq, Show)

data SchemaMigrationResult
  = SchemaCreated !Int
  | SchemaAlreadyCurrent !Int
  | SchemaMigrated !Int !Int
  deriving stock (Eq, Show)

databaseEngineLabel :: DatabaseEngine -> Text
databaseEngineLabel DatabasePostgresql = "PostgreSQL"
databaseEngineLabel DatabaseSqlite = "SQLite"

databaseEngineId :: DatabaseEngine -> Text
databaseEngineId DatabasePostgresql = "postgresql"
databaseEngineId DatabaseSqlite = "sqlite"

unknownDatabaseRuntimeInfo :: DatabaseRuntimeInfo
unknownDatabaseRuntimeInfo =
  DatabaseRuntimeInfo
    { driBackend = "unknown"
    , driVersion = "unknown"
    }

sqliteHeaderSize :: Int
sqliteHeaderSize = 100

sqliteHeaderVersionOffset :: Int
sqliteHeaderVersionOffset = 96

sqliteHeaderMagic :: BS.ByteString
sqliteHeaderMagic =
  BS.pack [83, 81, 76, 105, 116, 101, 32, 102, 111, 114, 109, 97, 116, 32, 51, 0]

defaultDatabase :: IO DatabaseConfig
#if defined(WITH_SQLITE)
defaultDatabase = DatabaseConfig DatabaseSqlite <$> defaultSqlitePath
#elif defined(WITH_POSTGRESQL)
defaultDatabase = pure $ DatabaseConfig DatabasePostgresql "postgresql://localhost/corvus"
#else
defaultDatabase = fail "Corvus was built without database backend support"
#endif

parseDatabase :: Maybe String -> IO (Either Text DatabaseConfig)
parseDatabase Nothing = Right <$> defaultDatabase
parseDatabase (Just value)
  | isPostgresqlUrl value = pure $ Right $ DatabaseConfig DatabasePostgresql value
  | hasUriScheme value =
      pure $
        Left $
          "unsupported database URI scheme in "
            <> T.pack value
            <> "; use a PostgreSQL URL or a SQLite file path"
  | otherwise = pure $ Right $ DatabaseConfig DatabaseSqlite value

-- | Connections retain the caller's logger for all subsequent SQL queries.
createDatabasePool :: DatabaseConfig -> LoggingT IO (Pool SqlBackend)
createDatabasePool cfg =
  case dcEngine cfg of
    DatabasePostgresql -> createPostgresqlPoolChecked (dcValue cfg)
    DatabaseSqlite -> createSqlitePoolChecked (dcValue cfg)

createPostgresqlPoolChecked :: String -> LoggingT IO (Pool SqlBackend)
#if defined(WITH_POSTGRESQL)
createPostgresqlPoolChecked value =
  createPostgresqlPool (pack value) 10
#else
createPostgresqlPoolChecked _ =
  liftIO $ ioError $ userError "this corvus binary was built without PostgreSQL support"
#endif

createSqlitePoolChecked :: String -> LoggingT IO (Pool SqlBackend)
#if defined(WITH_SQLITE)
createSqlitePoolChecked value = do
  liftIO $ ensureSqliteParent value
  pool <- createSqlitePool (T.pack value) 1
  liftIO $ runSqlPool
    ( do
        rawExecute "PRAGMA foreign_keys = ON" []
        rawExecute "PRAGMA journal_mode = WAL" []
        rawExecute "PRAGMA busy_timeout = 5000" []
    )
    pool
  pure pool
#else
createSqlitePoolChecked _ =
  liftIO $ ioError $ userError "this corvus binary was built without SQLite support"
#endif

decideSchemaMigration :: Int -> Int -> SchemaMigrationDecision
decideSchemaMigration storedVersion expectedVersion
  | storedVersion == expectedVersion = SchemaMigrationNotNeeded
  | storedVersion < expectedVersion = SchemaMigrationNeeded
  | otherwise = SchemaMigrationRefusedNewer

runDatabaseMigrations :: DatabaseConfig -> Pool SqlBackend -> IO (Either SchemaMigrationError SchemaMigrationResult)
runDatabaseMigrations = runDatabaseMigrationsWith currentSchemaVersion Migrations.migrations

-- | Injectable registry for testing ordering, retirement and atomic failure.
runDatabaseMigrationsWith :: Int -> [Migration] -> DatabaseConfig -> Pool SqlBackend -> IO (Either SchemaMigrationError SchemaMigrationResult)
runDatabaseMigrationsWith current migrations cfg pool = try $ runSqlPool initialize pool
  where
    initialize = do
      -- Validate the registry even on fresh/current databases.
      _ <- either throwM pure $ planMigrations current migrations current
      tables <- databaseTables (dcEngine cfg)
      stored <- if "schema_version" `elem` tables then readSchemaVersion else pure Nothing
      case stored of
        Nothing
          | not (any (/= "schema_version") tables) -> do
              createCurrentSchema (dcEngine cfg)
              ensureSchemaVersionTable
              writeSchemaVersion current
              pure $ SchemaCreated current
          | otherwise -> throwM $ SchemaVersionInvalid "existing tables have no recorded version"
        Just version -> do
          pending <- either throwM pure $ planMigrations current migrations version
          if null pending
            then pure $ SchemaAlreadyCurrent version
            else do
              executeMigrations (dcEngine cfg) writeSchemaVersion pending
              pure $ SchemaMigrated version current

databaseTables :: (MonadIO m) => DatabaseEngine -> ReaderT SqlBackend m [Text]
databaseTables engine = map unSingle <$> rawSql query []
  where
    query = case engine of
      DatabaseSqlite -> "SELECT name FROM sqlite_master WHERE type = 'table' AND name NOT LIKE 'sqlite_%'"
      DatabasePostgresql -> "SELECT table_name FROM information_schema.tables WHERE table_schema = current_schema() AND table_type = 'BASE TABLE'"

ensureSchemaVersionTable :: (MonadIO m) => ReaderT SqlBackend m ()
ensureSchemaVersionTable =
  rawExecute
    "CREATE TABLE IF NOT EXISTS schema_version (id INTEGER PRIMARY KEY, version INTEGER NOT NULL)"
    []

-- | The caller first checks whether the metadata table exists. An absent row
-- is distinct from version zero, which is never a supported stored version.
readSchemaVersion :: (MonadIO m) => ReaderT SqlBackend m (Maybe Int)
readSchemaVersion = do
  rows <- rawSql "SELECT id, version FROM schema_version" []
  case rows of
    [] -> pure Nothing
    [(Single rowId, Single version)] | (rowId :: Int) == 1 && version > 0 -> pure $ Just version
    _ -> liftIO $ throwIO $ SchemaVersionInvalid "expected one row with id = 1 and a positive version"

writeSchemaVersion :: (MonadIO m) => Int -> ReaderT SqlBackend m ()
writeSchemaVersion version = do
  rawExecute "DELETE FROM schema_version WHERE id = 1" []
  rawExecute
    "INSERT INTO schema_version (id, version) VALUES (1, ?)"
    [PersistInt64 $ fromIntegral version]

-- | Used only for an empty database, never to reconcile an existing schema.
createCurrentSchema :: (MonadIO m) => DatabaseEngine -> ReaderT SqlBackend m ()
createCurrentSchema engine = do
  case engine of
    DatabaseSqlite -> runSqliteMigrations
    DatabasePostgresql -> runMigration migrateAll
  rawExecute "CREATE INDEX task_parent_idx ON task(parent)" []

runSqliteMigrations :: (MonadIO m) => ReaderT SqlBackend m ()
runSqliteMigrations = do
  sqlStatements <- showMigration migrateAll
  mapM_ (\sql -> rawExecute (sqliteAutoincrementSql sql) []) sqlStatements

sqliteAutoincrementSql :: Text -> Text
sqliteAutoincrementSql sql
  | "CREATE TABLE " `T.isPrefixOf` sql =
      T.replace "\"id\" INTEGER PRIMARY KEY" "\"id\" INTEGER PRIMARY KEY AUTOINCREMENT" sql
  | otherwise = sql

getDatabaseRuntimeInfo :: DatabaseConfig -> Pool SqlBackend -> IO DatabaseRuntimeInfo
getDatabaseRuntimeInfo cfg pool = do
  version <- getDatabaseRuntimeVersion cfg pool
  pure
    DatabaseRuntimeInfo
      { driBackend = databaseEngineId (dcEngine cfg)
      , driVersion = fromRight "unknown" version
      }

getDatabaseRuntimeVersion :: DatabaseConfig -> Pool SqlBackend -> IO (Either SomeException Text)
getDatabaseRuntimeVersion cfg pool =
  try $
    case dcEngine cfg of
      DatabasePostgresql -> querySingleText "SHOW server_version"
      DatabaseSqlite -> querySingleText "SELECT sqlite_version()"
  where
    querySingleText sql = do
      rows <- runSqlPool (rawSql sql []) pool
      case rows of
        Single version : _ -> pure version
        [] -> pure "unknown"

readSqliteHeaderVersion :: FilePath -> IO (Maybe Int)
readSqliteHeaderVersion ":memory:" = pure Nothing
readSqliteHeaderVersion path = do
  result <- try readHeader :: IO (Either SomeException (Maybe Int))
  pure $ fromRight Nothing result
  where
    readHeader = do
      exists <- doesFileExist path
      if not exists
        then pure Nothing
        else withBinaryFile path ReadMode $ \handle -> do
          header <- BS.hGet handle sqliteHeaderSize
          pure $
            if BS.length header < sqliteHeaderSize || BS.take 16 header /= sqliteHeaderMagic
              then Nothing
              else Just $ readBigEndian32 $ BS.take 4 $ BS.drop sqliteHeaderVersionOffset header

readBigEndian32 :: BS.ByteString -> Int
readBigEndian32 =
  BS.foldl' (\acc byte -> acc * 256 + fromIntegral byte) 0

sqliteVersionNumberFromText :: Text -> Maybe Int
sqliteVersionNumberFromText value =
  case T.splitOn "." value of
    [majorText, minorText, patchText] ->
      sqliteVersionNumber
        <$> parseComponent majorText
        <*> parseComponent minorText
        <*> parseComponent patchText
    _ -> Nothing
  where
    parseComponent component
      | T.null component = Nothing
      | T.any (not . isDigit) component = Nothing
      | otherwise = Just $ T.foldl' (\acc c -> acc * 10 + fromEnum c - fromEnum '0') 0 component
    sqliteVersionNumber major minor patch = major * 1000000 + minor * 1000 + patch

warnIfSqliteHeaderVersionMismatch :: DatabaseConfig -> LoggingT IO ()
warnIfSqliteHeaderVersionMismatch cfg =
  case dcEngine cfg of
    DatabasePostgresql -> pure ()
    DatabaseSqlite -> warnIfSqliteHeaderVersionMismatch' (dcValue cfg)

warnIfSqliteHeaderVersionMismatch' :: FilePath -> LoggingT IO ()
#if defined(WITH_SQLITE)
warnIfSqliteHeaderVersionMismatch' path
  | path == ":memory:" = pure ()
  | otherwise = do
      headerVersion <- liftIO $ readSqliteHeaderVersion path
      runtimeVersion <- liftIO currentSqliteRuntimeVersionNumber
      case (headerVersion, runtimeVersion) of
        (Just fileVersion, Just currentVersion) ->
          when (fileVersion /= currentVersion) $
            logWarnN $
              "SQLite database "
                <> T.pack path
                <> " was last modified by SQLite "
                <> sqliteVersionNumberToText fileVersion
                <> " ("
                <> T.pack (show fileVersion)
                <> "), but this binary uses SQLite "
                <> sqliteVersionNumberToText currentVersion
                <> " ("
                <> T.pack (show currentVersion)
                <> "); continuing startup"
        _ -> pure ()
#else
warnIfSqliteHeaderVersionMismatch' _ = pure ()
#endif

#if defined(WITH_SQLITE)
currentSqliteRuntimeVersionNumber :: IO (Maybe Int)
currentSqliteRuntimeVersionNumber = do
  result <- try queryVersion :: IO (Either SomeException (Maybe Int))
  pure $ fromRight Nothing result
  where
    queryVersion =
      bracket (Sqlite.open ":memory:") Sqlite.close $ \conn ->
        bracket (Sqlite.prepare conn "SELECT sqlite_version()") Sqlite.finalize $ \stmt -> do
          stepResult <- Sqlite.step stmt
          case stepResult of
            Sqlite.Row -> do
              versionValue <- Sqlite.column stmt 0
              case versionValue of
                PersistText versionText -> pure $ sqliteVersionNumberFromText versionText
                _ -> pure Nothing
            Sqlite.Done -> pure Nothing

sqliteVersionNumberToText :: Int -> Text
sqliteVersionNumberToText versionNumber =
  T.pack $
    show (versionNumber `div` 1000000)
      <> "."
      <> show ((versionNumber `div` 1000) `mod` 1000)
      <> "."
      <> show (versionNumber `mod` 1000)

#endif

isPostgresqlUrl :: String -> Bool
isPostgresqlUrl value =
  "postgresql://" `T.isPrefixOf` lowered
    || "postgres://" `T.isPrefixOf` lowered
  where
    lowered = T.toLower (T.pack value)

hasUriScheme :: String -> Bool
hasUriScheme value =
  case break (== ':') value of
    ([], _) -> False
    (scheme, ':' : _) -> all isSchemeChar scheme && any isAsciiAlpha scheme
    _ -> False
  where
    isSchemeChar c = isAlphaNum c || c == '+' || c == '-' || c == '.'
    isAsciiAlpha c = isAsciiLower c || isAsciiUpper c

#if defined(WITH_SQLITE)
defaultSqlitePath :: IO FilePath
defaultSqlitePath = do
  mDataHome <- lookupEnv "XDG_DATA_HOME"
  case mDataHome of
    Just dir | not (null dir) -> pure $ dir </> "corvus" </> "corvus.db"
    Nothing -> do
      home <- getHomeDirectory
      pure $ home </> ".local" </> "share" </> "corvus" </> "corvus.db"
    Just _ -> do
      home <- getHomeDirectory
      pure $ home </> ".local" </> "share" </> "corvus" </> "corvus.db"

ensureSqliteParent :: FilePath -> IO ()
ensureSqliteParent ":memory:" = pure ()
ensureSqliteParent path = createDirectoryIfMissing True (takeDirectory path)
#endif
