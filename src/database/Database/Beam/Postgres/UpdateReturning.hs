{-# LANGUAGE MonoLocalBinds #-}

module Database.Beam.Postgres.UpdateReturning (
  updateReturningOldAndNew,
) where

import Data.ByteString (ByteString)
import Data.Functor.Identity (Identity)
import Database.Beam (Beamable, DatabaseEntity, QAssignment, QExpr, QField, TableEntity, update)
import Database.Beam.Backend.SQL (FromBackendRow, MonadBeam, runReturningList)
import Database.Beam.Postgres (Postgres)
import Database.Beam.Postgres.Syntax (
  PgCommandSyntax (..),
  PgCommandType (..),
  PgSyntax,
  PgUpdateSyntax (..),
  emit,
  pgQuotedIdentifier,
  pgSepBy,
 )
import Database.Beam.Query (SqlUpdate (..))
import Database.Beam.Schema.Tables (Columnar' (..), TableField (..), TableSettings, allBeamValues)
import Prelude

updateReturningOldAndNew ::
  (MonadBeam Postgres m, Beamable tbl, FromBackendRow Postgres (tbl Identity)) =>
  DatabaseEntity Postgres db (TableEntity tbl)
  -> (forall s. tbl (QField s) -> QAssignment Postgres s)
  -> (forall s. tbl (QExpr Postgres s) -> QExpr Postgres s Bool)
  -> m [(tbl Identity, tbl Identity)]
updateReturningOldAndNew table assignments condition =
  case update table assignments condition of
    SqlIdentityUpdate -> pure []
    SqlUpdate settings (PgUpdateSyntax syntax) ->
      runReturningList $
        PgCommandSyntax PgCommandTypeDataUpdateReturning $
          syntax
            <> emit " RETURNING "
            <> pgSepBy (emit ", ") (columns "old" settings <> columns "new" settings)

columns :: (Beamable tbl) => ByteString -> TableSettings tbl -> [PgSyntax]
columns alias =
  allBeamValues (\(Columnar' field) -> emit alias <> emit "." <> pgQuotedIdentifier (_fieldName field))
