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
import Repartix.ULID (MonadGenerarULID (..), ULID)
import Site.Api (
  PedidoDePreviewDeAccion (..),
  PreviewDeAccion (..),
  ResultadoAccionDeRepartija (..),
  ResultadoClaim (..),
  ResultadoPreviewDeAccion (..),
 )
import Site.Handler.Utils
import Site.Types

handleRepartijaGet :: ULID -> AppHandler RepartijaForFrontend
handleRepartijaGet repartijaId = do
  runBeamFastRead (fetchRepartija repartijaId)
    `orElseMay` throwJsonError err404 "Repartija no encontrada"

handleRepartijaClaimPut :: Maybe User -> Maybe ULID -> ULID -> RepartijaClaim -> AppHandler ResultadoClaim
handleRepartijaClaimPut sesion declarado repartijaId repartijaClaim =
  runBeamWrite
    ( enRepartijaEditable (fetchUbicacionDeRepartija repartijaId) $ \ubicacion ->
        saveRepartijaClaim (actorDe sesion declarado) ubicacion repartijaClaim
    )
    & orElseNoEncontradoONoEditable "Repartija no encontrada"
    <&> either (uncurry ClaimRechazado) ClaimAceptado

handleRepartijaClaimDelete :: Maybe User -> Maybe ULID -> ULID -> AppHandler RepartijaForFrontend
handleRepartijaClaimDelete sesion declarado claimId =
  runBeamWrite
    ( enRepartijaEditable (fetchUbicacionDeClaim claimId) $ \ubicacion ->
        deleteRepartijaClaim (actorDe sesion declarado) ubicacion claimId
    )
    & orElseNoEncontradoONoEditable "Claim no encontrado"

handleRepartijaNoConsumioPut :: Maybe User -> Maybe ULID -> ULID -> ULID -> AppHandler RepartijaForFrontend
handleRepartijaNoConsumioPut sesion declarado repartijaId participanteId =
  runBeamWrite
    ( enRepartijaEditable (fetchUbicacionDeRepartija repartijaId) $ \ubicacion ->
        marcarNoConsumio (actorDe sesion declarado) ubicacion (ParticipanteId participanteId)
    )
    & orElseNoEncontradoONoEditable "Repartija no encontrada"

handleRepartijaNoConsumioDelete :: Maybe User -> Maybe ULID -> ULID -> ULID -> AppHandler RepartijaForFrontend
handleRepartijaNoConsumioDelete sesion declarado repartijaId participanteId =
  runBeamWrite
    ( enRepartijaEditable (fetchUbicacionDeRepartija repartijaId) $ \ubicacion ->
        desmarcarNoConsumio (actorDe sesion declarado) ubicacion (ParticipanteId participanteId)
    )
    & orElseNoEncontradoONoEditable "Repartija no encontrada"

handleRepartijaAccionPreview :: PedidoDePreviewDeAccion -> AppHandler ResultadoPreviewDeAccion
handleRepartijaAccionPreview pedido = do
  nuevoItemId <- generarULID
  pure
    $ case AccionDeRepartija.aplicarAccionDeRepartija nuevoItemId pedido.accion pedido.repartija of
      Left motivo -> PreviewDeAccionRechazada motivo
      Right repartija ->
        PreviewDeAccionAceptada
          PreviewDeAccion{repartija = repartija, detalle = detalleRepartija repartija}

handleRepartijaAccion :: Maybe User -> Maybe ULID -> ULID -> AccionDeRepartija -> AppHandler ResultadoAccionDeRepartija
handleRepartijaAccion sesion declarado repartijaId accion =
  runBeamWrite
    ( enRepartijaEditable (fetchUbicacionDeRepartija repartijaId) $ \ubicacion ->
        aplicarAccionDeRepartija (actorDe sesion declarado) ubicacion accion
    )
    & orElseNoEncontradoONoEditable "Repartija no encontrada"
    <&> either AccionDeRepartijaRechazada AccionDeRepartijaAceptada

enRepartijaEditable ::
  Pg (Maybe UbicacionDeRepartija)
  -> (UbicacionDeRepartija -> Pg a)
  -> Pg (Maybe (Either GrupoNoEditable a))
enRepartijaEditable ubicar accion =
  ubicar >>= traverse (\ubicacion -> withGrupoDescongelado ubicacion.grupoId (accion ubicacion))

orElseNoEncontradoONoEditable ::
  Text -> AppHandler (Maybe (Either GrupoNoEditable a)) -> AppHandler a
orElseNoEncontradoONoEditable mensaje resultado =
  (resultado `orElseMay` throwJsonError err404 mensaje)
    `orElse` throwGrupoNoEditable
