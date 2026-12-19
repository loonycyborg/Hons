{-# LANGUAGE BlockArguments
           , DerivingStrategies
           , DeriveGeneric
           , DeriveAnyClass
           , UndecidableInstances
           , DataKinds
           , EmptyDataDecls
           , OverloadedStrings
           , QuasiQuotes
           , TemplateHaskellQuotes
           , TypeFamilies
           , DuplicateRecordFields
#-}
module Db where
import qualified Data.ByteString as B
import Control.Monad.IO.Class  (liftIO)
import Database.Beam.Sqlite
import Database.Beam
import Database.Beam.Migrate
import Database.Beam.Migrate.Simple
import Database.Beam.Sqlite.Migrate
import Database.Beam.Backend.SQL.BeamExtensions ( runInsertReturningList, BeamHasInsertOnConflict (..), SqlSerial(..) )
import Database.SQLite.Simple
import Database.SQLite.Simple.QQ
import Language.Haskell.TH (Extension(DeriveAnyClass))
import Data.Int (Int64)
import Data.Bifunctor (bimap)
import qualified Data.HashSet as HS
import qualified Data.Text as T
import qualified Data.Text.Short as TS
import qualified Data.Text.Short.Unsafe as TSU
import System.Directory (removeFile, doesFileExist)
import Control.Monad (when)
import Data.Coerce (coerce)
import System.Posix (modificationTimeHiRes, getFileStatus)
import System.OsString.Internal.Types (OsString (..), PosixString (..))

import Node

data DbNodeT f
    = DbNode
    { ty   :: Columnar f T.Text
    , name :: Columnar f T.Text
    } deriving (Generic, Beamable)
type DbNode = DbNodeT Identity
deriving instance Show DbNode
deriving instance Eq DbNode

-- | Convert the database representation of a node directly to 'Node'.
-- Uses unsafe string conversions under assumption that it reads
-- nodes written there previously by 'nodeToDb' thus no string encoding
-- or path canonicalization is needed
dbToNode :: DbNode -> Node
dbToNode (DbNode ty name) = case ty of
    "fs"    -> FsNode $ OsString $ PosixString $ TS.toShortByteString $ TS.fromText $ name
    "value" -> mkValue $ T.unpack name

-- | Convert a 'Node' value to its database representation.
-- Uses unsafe string conversions between 'OsPath' and 'Text' since it's a hot code path
nodeToDb :: Node -> DbNode
nodeToDb (FsNode name) = DbNode "fs" (TS.toText $ TSU.fromShortByteStringUnsafe $ getPosixString $ coerce $ name)
nodeToDb (ValueNode name ty) = case ty == mkUnitTyHolder of
    True  -> DbNode "value" (T.pack name)
    False -> error "Caching typed nodes not supported yet"

data NodesT f
    = Nodes
    { nodeId         :: Columnar f (SqlSerial Int64)
    , persistent_id  :: Columnar f Int64
    , generation     :: Columnar f Int64
    , node           :: DbNodeT  f
    , existed        :: Columnar f Bool
    , value          :: Columnar f (Maybe B.ByteString)
    , timestamp      :: Columnar f Int64
    , signature      :: Columnar f B.ByteString
    , task_signature :: Columnar f (Maybe B.ByteString)
    , task_status    :: Columnar f (Maybe Bool) }
    deriving (Generic, Beamable)

instance Table NodesT where
    data PrimaryKey NodesT f = NodeId (Columnar f (SqlSerial Int64)) deriving (Generic, Beamable)
    primaryKey = NodeId <$> (.nodeId)

type Nodes = NodesT Identity
deriving instance Show Nodes
deriving instance Eq Nodes

data ImplicitDepsT f =
    ImplicitDeps
    { scanner  :: PrimaryKey NodesT f
    , target   :: DbNodeT f
    , implicit :: DbNodeT f
    } deriving (Generic, Beamable)

instance Table ImplicitDepsT where
    data PrimaryKey ImplicitDepsT f = NoPrimaryKey deriving (Generic, Beamable)
    primaryKey _ = NoPrimaryKey

type ImplicitDeps = ImplicitDepsT Identity

data DependenciesT f =
    Dependencies
    { target                   :: PrimaryKey NodesT f
    , source                   :: PrimaryKey NodesT f
    } deriving (Generic, Beamable)

instance Table DependenciesT where
    data PrimaryKey DependenciesT f = DependenciesKey (PrimaryKey NodesT f) (PrimaryKey NodesT f) deriving (Generic, Beamable)
    primaryKey = DependenciesKey <$> (.target) <*> (.source)

type Dependencies = DependenciesT Identity

data NodeMetaData f = NodeMetaData
    { nodes         :: f (TableEntity NodesT)
    , implicit_deps :: f (TableEntity ImplicitDepsT)
    , dependencies  :: f (TableEntity DependenciesT) }
      deriving (Generic, Database Sqlite)

nodeMetaDataChecked :: CheckedDatabaseSettings Sqlite NodeMetaData
nodeMetaDataChecked = defaultMigratableDbSettings

nodeMetaData :: DatabaseSettings Sqlite NodeMetaData
nodeMetaData = unCheckDatabase nodeMetaDataChecked

setupSchema :: Connection -> IO Connection
setupSchema conn = do
    execute_ conn [sql|
        create table if not exists nodes(
            id INTEGER PRIMARY KEY AUTOINCREMENT NOT NULL,
            persistent_id BIGINT NOT NULL,
            generation BIGINT NOT NULL,
            node__ty VARCHAR NOT NULL,
            node__name VARCHAR NOT NULL,
            existed BOOLEAN NOT NULL,
            value BLOB,
            timestamp BIGINT NOT NULL,
            signature BLOB NOT NULL,
            task_signature BLOB,
            task_status BOOL
        )
    |]

    execute_ conn [sql|
        create table if not exists implicit_deps(
            scanner__id INTEGER NOT NULL REFERENCES nodes(id),
            target__ty VARCHAR NOT NULL,
            target__name VARCHAR NOT NULL,
            implicit__ty VARCHAR NOT NULL,
            implicit__name VARCHAR NOT NULL,
            PRIMARY KEY (scanner__id, target__ty,  target__name, implicit__ty, implicit__name)
        ) WITHOUT ROWID
    |]

    execute_ conn [sql|
        create table if not exists dependencies(
            target__id INTEGER NOT NULL REFERENCES nodes(id),
            source__id INTEGER NOT NULL REFERENCES nodes(id),
            PRIMARY KEY (target__id, source__id)
        ) WITHOUT ROWID
    |]

    execute_ conn "create index if not exists node_identity_index on nodes (node__ty, node__name)"
    execute_ conn "create unique index if not exists node_archive_index on nodes (generation, node__ty, node__name)"
    execute_ conn "create index if not exists node_persistent_index on nodes (persistent_id)"

    execute_ conn "create index if not exists impdep_scanner on implicit_deps (scanner__id)"

    execute_ conn "create index if not exists target_dep_index on dependencies (target__id)"
    execute_ conn "create index if not exists source_dep_index on dependencies (source__id)"

    runBeamSqlite conn do
        result <- verifySchema migrationBackend nodeMetaDataChecked
        case result of
            VerificationSucceeded -> return conn
            VerificationFailed predicates -> do
                liftIO $ mapM print predicates
                fail "Beam and SQL schemes don't match!"

openDb :: FilePath -> IO Connection
openDb filename = do
    existed <- doesFileExist filename
    conn <- open filename
    conn <- runBeamSqlite conn do
        result <- verifySchema migrationBackend nodeMetaDataChecked
        case result of
            VerificationSucceeded -> return conn
            _ -> liftIO do
                when existed do
                    putStrLn "Failed to recognize node database scheme. It will be reinitialized."
                close conn
                removeFile filename
                conn <- open filename
                setupSchema conn
    execute_ conn "PRAGMA foreign_keys = ON;"
    return conn

getNodeInfo :: Connection -> Node -> IO (Maybe Nodes)
getNodeInfo conn node = do
    r <- runBeamSqlite conn do
        runSelectReturningList $
            select do
                limit_ 1 $ orderBy_ (desc_ . (.generation)) do
                    metadata <- all_ nodeMetaData.nodes
                    guard_ (val_ (nodeToDb node) ==. metadata.node)
                    return metadata
    return case r of
        [n] -> Just n
        []   -> Nothing

initNodeInfo :: Connection -> Node -> Bool -> Maybe B.ByteString -> Int64 -> B.ByteString -> Maybe B.ByteString -> Maybe Bool -> IO Nodes
initNodeInfo conn node exists value timestamp signature taskSignature taskStatus = do
    runBeamSqlite conn do
        Just next_persistent_id <- runSelectReturningOne $ select do
            aggregate_ (\node -> maybe_ 0 (+1) (max_ node.persistent_id)) $ all_ nodeMetaData.nodes
        [result] <- runInsertReturningList do
            insert nodeMetaData.nodes $
                insertExpressions [Nodes
                    default_
                    (val_ next_persistent_id)
                    0
                    (val_ $ nodeToDb node)
                    (val_ exists)
                    (val_ value)
                    (val_ timestamp)
                    (val_ signature)
                    (val_ taskSignature)
                    (val_ taskStatus)
                ]
        return result

updateNodeInfo :: Connection -> Nodes -> Bool -> Maybe B.ByteString -> Int64 -> B.ByteString -> Maybe B.ByteString -> Maybe Bool -> IO Nodes
updateNodeInfo conn prevNodeInfo exists value timestamp signature taskSignature taskStatus = do
    runBeamSqlite conn do
        [result] <- runInsertReturningList do
            insert nodeMetaData.nodes $
                insertExpressions [Nodes
                    default_
                    (val_ prevNodeInfo.persistent_id)
                    (val_ prevNodeInfo.generation + 1)
                    (val_ prevNodeInfo.node)
                    (val_ exists)
                    (val_ value)
                    (val_ timestamp)
                    (val_ signature)
                    (val_ taskSignature)
                    (val_ taskStatus)
                ]
        return result

insertImplicitDeps :: Connection -> Nodes -> [(Node, Node)] -> IO ()
insertImplicitDeps conn scanner imps = do
    let rows = fmap (uncurry (ImplicitDeps (NodeId scanner.nodeId)) . bimap nodeToDb nodeToDb) imps

    runBeamSqlite conn do
        runInsert do
            insertOnConflict nodeMetaData.implicit_deps (insertValues rows) anyConflict onConflictDoNothing

selectImplicitDeps :: Connection -> Nodes -> IO [(Node, Node)]
selectImplicitDeps conn nid = do
    map (bimap dbToNode dbToNode) <$> runBeamSqlite conn do
        runSelectReturningList $
            select do
                implicit <- all_ nodeMetaData.implicit_deps
                guard_ (val_ (NodeId nid.nodeId) ==. implicit.scanner)
                return (implicit.target, implicit.implicit)

insertDependencies :: Connection -> Nodes -> [Nodes] -> IO ()
insertDependencies conn ni snis =
    runBeamSqlite conn do
        runDelete do
            delete nodeMetaData.dependencies \(Dependencies (NodeId nid) _) -> nid ==. val_ ni.nodeId
        runInsert do
            insertOnConflict nodeMetaData.dependencies (do
                insertValues $ map (Dependencies (NodeId ni.nodeId) . NodeId . (.nodeId)) snis)
                anyConflict onConflictDoNothing

findObsoleteDependencies :: Connection -> Nodes -> [Nodes] -> IO (HS.HashSet Int64)
findObsoleteDependencies conn ni snis = if null snis then pure HS.empty else do
    prev_deps <- coerce <$> runBeamSqlite conn do
        runSelectReturningList do
            select do
                Dependencies (NodeId target) (NodeId source) <- all_ nodeMetaData.dependencies
                guard_ $ target ==. val_ ni.nodeId
                return source
    return $ HS.fromList (fmap (unSerial . (.nodeId)) snis) `HS.difference` HS.fromList prev_deps
