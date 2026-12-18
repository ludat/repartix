module Site.Handler.Transferencias (
  handleBorrarTransferencia,
  handleCrearTransferencia,
  handleDesmarcarTransferencia,
  handleEditarTransferencia,
  handleGetTransferencias,
  handleSaldarTransferencia,
) where

import Servant

import Preludat
import Repartix
import Repartix.Persistence (
  borrarTransferencia,
  crearTransferenciaSaldada,
  desmarcarTransferenciaSaldada,
  editarTransferencia,
  fetchGrupo,
  fetchTransferencias,
  marcarTransferenciaSaldada,
  withGrupoDescongelado,
 )
import Site.Api
import Site.Handler.Utils (
  actorDe,
  err423,
  runBeamFastRead,
  runBeamWrite,
  throwGrupoNoEditable,
  throwJsonError,
 )
import Site.Types

handleGetTransferencias :: ULID -> AppHandler [Transferencia]
handleGetTransferencias grupoId = do
  _ <-
    runBeamFastRead (fetchGrupo grupoId)
      `orElseMay` throwJsonError err404 "Grupo no encontrado"
  runBeamFastRead $ fetchTransferencias grupoId

-- | Marca como hecha una de las transferencias que dejó el congelamiento. No
-- crea un pago: la transferencia hecha ya mueve los netos por sí sola, y además
-- sobrevive al descongelar, así que la plata transferida no se pierde.
handleSaldarTransferencia :: Maybe User -> Maybe ULID -> ULID -> ULID -> AppHandler Transferencia
handleSaldarTransferencia sesion declarado grupoId transferenciaId = do
  _ <-
    runBeamFastRead (fetchGrupo grupoId)
      `orElseMay` throwJsonError err404 "Grupo no encontrado"
  runBeamWrite (marcarTransferenciaSaldada (actorDe sesion declarado) grupoId transferenciaId)
    `orElseMay` throwJsonError err404 "Transferencia no encontrada"

handleDesmarcarTransferencia :: Maybe User -> Maybe ULID -> ULID -> ULID -> AppHandler Transferencia
handleDesmarcarTransferencia sesion declarado grupoId transferenciaId = do
  -- Al revés que las demás: necesita el grupo congelado. Se chequea en la misma
  -- transacción para que un descongelamiento concurrente, que borra las
  -- pendientes, no deje una pendiente nueva en un grupo descongelado.
  runBeamWrite
    ( fetchGrupo grupoId >>= \case
        Nothing -> pure $ Left (err404, "Grupo no encontrado")
        Just grupo
          | not (estaCongelado grupo) -> pure $ Left (err423, "El grupo no está congelado")
          | otherwise ->
              desmarcarTransferenciaSaldada (actorDe sesion declarado) grupoId transferenciaId
                <&> maybeToRight (err404, "Transferencia no encontrada")
    )
    `orElse` uncurry throwJsonError

handleCrearTransferencia :: Maybe User -> Maybe ULID -> ULID -> NuevaTransferenciaParams -> AppHandler Transferencia
handleCrearTransferencia sesion declarado grupoId params = do
  runBeamWrite
    ( withGrupoDescongelado grupoId
        $ crearTransferenciaSaldada (actorDe sesion declarado) grupoId params.from params.to params.monto params.moneda
    )
    `orElse` throwGrupoNoEditable

-- | Como crear y borrar: congelado, las transferencias son el plan que se
-- calculó, y tocarlas a mano lo desarmaría.
handleEditarTransferencia :: Maybe User -> Maybe ULID -> ULID -> ULID -> NuevaTransferenciaParams -> AppHandler Transferencia
handleEditarTransferencia sesion declarado grupoId transferenciaId params =
  ( runBeamWrite
      ( withGrupoDescongelado grupoId
          $ editarTransferencia (actorDe sesion declarado) grupoId transferenciaId params.from params.to params.monto params.moneda
      )
      `orElse` throwGrupoNoEditable
  )
    `orElseMay` throwJsonError err404 "Transferencia no encontrada"

handleBorrarTransferencia :: Maybe User -> Maybe ULID -> ULID -> ULID -> AppHandler ULID
handleBorrarTransferencia sesion declarado grupoId transferenciaId = do
  runBeamWrite (withGrupoDescongelado grupoId $ borrarTransferencia (actorDe sesion declarado) grupoId transferenciaId)
    `orElse` throwGrupoNoEditable
  pure transferenciaId
