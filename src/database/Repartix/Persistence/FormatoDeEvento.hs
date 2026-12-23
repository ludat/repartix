-- | Cómo se guarda un 'TipoEvento' en @eventos_grupo@: la columna @tipo@ dice
-- qué evento es, en qué versión, y el payload lleva solo sus datos. Los nombres
-- de esta tabla son el formato guardado y no se cambian nunca: los constructores
-- de Haskell se pueden renombrar. Si los datos de un tipo cambian, es otro tipo:
-- se agrega la versión siguiente (@pago.editado.v2@), se escribe esa, y la
-- anterior se sigue leyendo y se convierte a lo de ahora.
module Repartix.Persistence.FormatoDeEvento (
  entidadDeEvento,
  leerEvento,
  payloadDeEvento,
  tipoDeEvento,
) where

import Data.Aeson (FromJSON, Value)
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Protolude

import Repartix.Evento
import Repartix.ULID (ULID)

tipoDeEvento :: TipoEvento -> Text
tipoDeEvento = \case
  GrupoCreado _ -> "grupo.creado.v1"
  GrupoEditado _ -> "grupo.editado.v1"
  GrupoCongelado -> "grupo.congelado.v1"
  GrupoDescongelado -> "grupo.descongelado.v1"
  ParticipanteAgregado _ -> "participante.agregado.v1"
  ParticipanteEditado _ -> "participante.editado.v1"
  ParticipanteBorrado _ -> "participante.borrado.v1"
  ParticipanteReclamado _ -> "participante.reclamado.v1"
  ParticipanteLiberado _ -> "participante.liberado.v1"
  PagoCreado _ -> "pago.creado.v1"
  PagoEditado _ -> "pago.editado.v1"
  PagoBorrado _ -> "pago.borrado.v1"
  ItemReclamado _ -> "repartija.item_reclamado.v1"
  ReclamoDeItemQuitado _ -> "repartija.reclamo_quitado.v1"
  NoConsumioMarcado _ -> "repartija.no_consumio_marcado.v1"
  NoConsumioDesmarcado _ -> "repartija.no_consumio_desmarcado.v1"
  RepartijaEditada _ -> "repartija.editada.v1"
  TasasDeCambioActualizadas _ -> "tasas_de_cambio.actualizadas.v1"
  TransferenciaCreada _ -> "transferencia.creada.v1"
  TransferenciaEditada _ -> "transferencia.editada.v1"
  TransferenciaSaldada _ -> "transferencia.saldada.v1"
  TransferenciaDesaldada _ -> "transferencia.desaldada.v1"
  TransferenciaBorrada _ -> "transferencia.borrada.v1"

-- | Sobre qué entidad es el evento, para la columna @entidad_id@. Todo lo de una
-- repartija cuenta como del pago: es donde se ve.
entidadDeEvento :: TipoEvento -> Maybe ULID
entidadDeEvento = \case
  GrupoCreado _ -> Nothing
  GrupoEditado _ -> Nothing
  GrupoCongelado -> Nothing
  GrupoDescongelado -> Nothing
  ParticipanteAgregado a -> Just a.participante.id
  ParticipanteEditado e -> Just e.participante.id
  ParticipanteBorrado p -> Just p.id
  ParticipanteReclamado r -> Just r.participante.id
  ParticipanteLiberado r -> Just r.participante.id
  PagoCreado p -> Just p.id
  PagoEditado e -> Just e.pago.id
  PagoBorrado p -> Just p.id
  ItemReclamado r -> Just r.pago.id
  ReclamoDeItemQuitado r -> Just r.pago.id
  NoConsumioMarcado r -> Just r.pago.id
  NoConsumioDesmarcado r -> Just r.pago.id
  RepartijaEditada e -> Just e.pago.id
  TasasDeCambioActualizadas _ -> Nothing
  TransferenciaCreada t -> Just t.id
  TransferenciaEditada e -> Just e.transferencia.id
  TransferenciaSaldada t -> Just t.id
  TransferenciaDesaldada t -> Just t.id
  TransferenciaBorrada t -> Just t.id

payloadDeEvento :: TipoEvento -> Value
payloadDeEvento = \case
  GrupoCreado d -> Aeson.toJSON d
  GrupoEditado d -> Aeson.toJSON d
  GrupoCongelado -> sinDatos
  GrupoDescongelado -> sinDatos
  ParticipanteAgregado d -> Aeson.toJSON d
  ParticipanteEditado d -> Aeson.toJSON d
  ParticipanteBorrado d -> Aeson.toJSON d
  ParticipanteReclamado d -> Aeson.toJSON d
  ParticipanteLiberado d -> Aeson.toJSON d
  PagoCreado d -> Aeson.toJSON d
  PagoEditado d -> Aeson.toJSON d
  PagoBorrado d -> Aeson.toJSON d
  ItemReclamado d -> Aeson.toJSON d
  ReclamoDeItemQuitado d -> Aeson.toJSON d
  NoConsumioMarcado d -> Aeson.toJSON d
  NoConsumioDesmarcado d -> Aeson.toJSON d
  RepartijaEditada d -> Aeson.toJSON d
  TasasDeCambioActualizadas d -> Aeson.toJSON d
  TransferenciaCreada d -> Aeson.toJSON d
  TransferenciaEditada d -> Aeson.toJSON d
  TransferenciaSaldada d -> Aeson.toJSON d
  TransferenciaDesaldada d -> Aeson.toJSON d
  TransferenciaBorrada d -> Aeson.toJSON d
  where
    sinDatos = Aeson.object []

leerEvento :: Text -> Value -> Either Text TipoEvento
leerEvento tipo payload = case tipo of
  "grupo.creado.v1" -> GrupoCreado <$> datos
  "grupo.editado.v1" -> GrupoEditado <$> datos
  "grupo.congelado.v1" -> pure GrupoCongelado
  "grupo.descongelado.v1" -> pure GrupoDescongelado
  "participante.agregado.v1" -> ParticipanteAgregado <$> datos
  "participante.editado.v1" -> ParticipanteEditado <$> datos
  "participante.borrado.v1" -> ParticipanteBorrado <$> datos
  "participante.reclamado.v1" -> ParticipanteReclamado <$> datos
  "participante.liberado.v1" -> ParticipanteLiberado <$> datos
  "pago.creado.v1" -> PagoCreado <$> datos
  "pago.editado.v1" -> PagoEditado <$> datos
  "pago.borrado.v1" -> PagoBorrado <$> datos
  "repartija.item_reclamado.v1" -> ItemReclamado <$> datos
  "repartija.reclamo_quitado.v1" -> ReclamoDeItemQuitado <$> datos
  "repartija.no_consumio_marcado.v1" -> NoConsumioMarcado <$> datos
  "repartija.no_consumio_desmarcado.v1" -> NoConsumioDesmarcado <$> datos
  "repartija.editada.v1" -> RepartijaEditada <$> datos
  "tasas_de_cambio.actualizadas.v1" -> TasasDeCambioActualizadas <$> datos
  "transferencia.creada.v1" -> TransferenciaCreada <$> datos
  "transferencia.editada.v1" -> TransferenciaEditada <$> datos
  "transferencia.saldada.v1" -> TransferenciaSaldada <$> datos
  "transferencia.desaldada.v1" -> TransferenciaDesaldada <$> datos
  "transferencia.borrada.v1" -> TransferenciaBorrada <$> datos
  _ -> Left ("tipo de evento desconocido: " <> tipo)
  where
    datos :: (FromJSON a) => Either Text a
    datos = first toS (Aeson.parseEither Aeson.parseJSON payload)
