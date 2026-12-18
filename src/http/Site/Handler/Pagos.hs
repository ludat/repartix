{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeFamilies #-}

module Site.Handler.Pagos (
  handleDeletePago,
  handlePagoGet,
  handlePagoPost,
  handlePagoResumenPost,
  handlePagoUpdate,
  handlePagosGet,
  handlePagadoYConsumidoGet,
) where

import Preludat
import Repartix
import Repartix.Persistence (
  deletePago,
  fetchPagadoYConsumido,
  fetchPago,
  fetchShallowPagos,
  savePago,
  withGrupoDescongelado,
 )
import Site.Api
import Site.Handler.Utils (actorDe, runBeamFastRead, runBeamWrite, throwGrupoNoEditable)
import Site.Types

-- | El listado de gastos es la lectura más pesada de la app y no decide nada
-- que se vaya a escribir después, así que no paga el costo de SERIALIZABLE.
handlePagosGet :: ULID -> AppHandler [ShallowPago]
handlePagosGet grupoId = do
  runBeamFastRead $ fetchShallowPagos grupoId

handlePagadoYConsumidoGet :: ULID -> ULID -> AppHandler [PagadoYConsumido]
handlePagadoYConsumidoGet grupoId participanteId = do
  runBeamFastRead $ fetchPagadoYConsumido grupoId (ParticipanteId participanteId)

handlePagoGet :: ULID -> ULID -> AppHandler Pago
handlePagoGet grupoId pagoId = do
  runBeamFastRead (fetchPago grupoId pagoId)

handlePagoPost :: Maybe User -> Maybe ULID -> ULID -> Pago -> AppHandler Pago
handlePagoPost sesion declarado grupoId pago = do
  runBeamWrite (withGrupoDescongelado grupoId $ savePago (actorDe sesion declarado) grupoId pago)
    `orElse` throwGrupoNoEditable

handlePagoResumenPost :: Pago -> AppHandler ResumenPago
handlePagoResumenPost pago = do
  pure
    $ ResumenPago
      { resumen = resumenGastos2ResumenNetos $ getResumenGasto pago
      , resumenPagadores = getResumen pago.monto pago.pagadores
      , resumenDeudores = getResumen pago.monto pago.deudores
      }

handleDeletePago :: Maybe User -> Maybe ULID -> ULID -> ULID -> AppHandler ULID
handleDeletePago sesion declarado grupoId pagoId = do
  runBeamWrite (withGrupoDescongelado grupoId $ deletePago (actorDe sesion declarado) grupoId pagoId)
    `orElse` throwGrupoNoEditable
  pure pagoId

handlePagoUpdate :: Maybe User -> Maybe ULID -> ULID -> ULID -> Pago -> AppHandler Pago
handlePagoUpdate sesion declarado grupoId pagoId Pago{monto, moneda, nombre, fecha, pagadores, deudores} = do
  runBeamWrite (withGrupoDescongelado grupoId $ savePago (actorDe sesion declarado) grupoId Pago{pagoId, monto, moneda, nombre, fecha, pagadores, deudores})
    `orElse` throwGrupoNoEditable
