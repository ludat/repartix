{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeFamilies #-}

module Site.Handler.Repartijas (
  handleRepartijaAccion,
  handleRepartijaAccionPreview,
  handleRepartijaClaimDelete,
  handleRepartijaClaimPut,
  handleRepartijaGet,
  handleRepartijaNoConsumioDelete,
  handleRepartijaNoConsumioPut,
) where

import Servant (err404)

import Preludat
import Repartix (
  AccionDeRepartija,
  ParticipanteId (..),
  RepartijaClaim (..),
  RepartijaForFrontend (..),
  User,
  detalleRepartija,
 )
import Repartix.AccionDeRepartija qualified as AccionDeRepartija
import Repartix.Persistence
import Repartix.ULID (ULID)
import Repartix.ULID qualified as ULID
import Site.Api (
  PedidoDePreviewDeAccion (..),
  PreviewDeAccion (..),
  ResultadoAccionDeRepartija (..),
  ResultadoPreviewDeAccion (..),
 )
import Site.Handler.Utils
import Site.Types

handleRepartijaGet :: ULID -> AppHandler RepartijaForFrontend
handleRepartijaGet repartijaId = do
  runBeamFastRead (fetchRepartija repartijaId)
    `orElseMay` throwJsonError err404 "Repartija no encontrada"

handleRepartijaClaimPut :: Maybe User -> Maybe ULID -> ULID -> RepartijaClaim -> AppHandler RepartijaForFrontend
handleRepartijaClaimPut sesion declarado repartijaId repartijaClaim =
  runBeamWrite
    ( do
        maybeGrupoId <- fetchGrupoIdFromRepartija repartijaId
        case maybeGrupoId of
          Nothing -> pure Nothing
          Just grupoId ->
            Just <$> withGrupoDescongelado grupoId (saveRepartijaClaim (actorDe sesion declarado) repartijaId repartijaClaim)
    )
    & orElseNoEncontradoONoEditable "Repartija no encontrada"

handleRepartijaClaimDelete :: Maybe User -> Maybe ULID -> ULID -> AppHandler RepartijaForFrontend
handleRepartijaClaimDelete sesion declarado claimId =
  runBeamWrite
    ( do
        maybeGrupoId <- fetchGrupoIdFromClaim claimId
        case maybeGrupoId of
          Nothing -> pure Nothing
          Just grupoId -> Just <$> withGrupoDescongelado grupoId (deleteRepartijaClaim (actorDe sesion declarado) claimId)
    )
    & orElseNoEncontradoONoEditable "Claim no encontrado"

handleRepartijaNoConsumioPut :: Maybe User -> Maybe ULID -> ULID -> ULID -> AppHandler RepartijaForFrontend
handleRepartijaNoConsumioPut sesion declarado repartijaId participanteId =
  runBeamWrite
    ( do
        maybeGrupoId <- fetchGrupoIdFromRepartija repartijaId
        case maybeGrupoId of
          Nothing -> pure Nothing
          Just grupoId ->
            Just <$> withGrupoDescongelado grupoId (marcarNoConsumio (actorDe sesion declarado) repartijaId (ParticipanteId participanteId))
    )
    & orElseNoEncontradoONoEditable "Repartija no encontrada"

handleRepartijaNoConsumioDelete :: Maybe User -> Maybe ULID -> ULID -> ULID -> AppHandler RepartijaForFrontend
handleRepartijaNoConsumioDelete sesion declarado repartijaId participanteId =
  runBeamWrite
    ( do
        maybeGrupoId <- fetchGrupoIdFromRepartija repartijaId
        case maybeGrupoId of
          Nothing -> pure Nothing
          Just grupoId ->
            Just <$> withGrupoDescongelado grupoId (desmarcarNoConsumio (actorDe sesion declarado) repartijaId (ParticipanteId participanteId))
    )
    & orElseNoEncontradoONoEditable "Repartija no encontrada"

handleRepartijaAccionPreview :: PedidoDePreviewDeAccion -> AppHandler ResultadoPreviewDeAccion
handleRepartijaAccionPreview pedido = do
  nuevoItemId <- liftIO ULID.getULID
  pure
    $ case AccionDeRepartija.aplicarAccionDeRepartija nuevoItemId pedido.accion pedido.repartija of
      Left motivo -> PreviewDeAccionRechazada motivo
      Right repartija ->
        PreviewDeAccionAceptada
          PreviewDeAccion{repartija = repartija, detalle = detalleRepartija repartija}

handleRepartijaAccion :: Maybe User -> Maybe ULID -> ULID -> AccionDeRepartija -> AppHandler ResultadoAccionDeRepartija
handleRepartijaAccion sesion declarado repartijaId accion =
  runBeamWrite
    ( do
        maybeUbicacion <- fetchUbicacionDeRepartija repartijaId
        case maybeUbicacion of
          Nothing -> pure Nothing
          Just ubicacion ->
            Just <$> withGrupoDescongelado ubicacion.grupoId (aplicarAccionDeRepartija (actorDe sesion declarado) ubicacion accion)
    )
    & orElseNoEncontradoONoEditable "Repartija no encontrada"
    <&> either AccionDeRepartijaRechazada AccionDeRepartijaAceptada

orElseNoEncontradoONoEditable ::
  Text -> AppHandler (Maybe (Either GrupoNoEditable a)) -> AppHandler a
orElseNoEncontradoONoEditable mensaje resultado =
  (resultado `orElseMay` throwJsonError err404 mensaje)
    `orElse` throwGrupoNoEditable
