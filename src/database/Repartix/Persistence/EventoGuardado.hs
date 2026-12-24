{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | Cómo se guarda un 'Repartix.Evento.TipoEvento' en @eventos_grupo@: la
-- columna @tipo@ dice qué evento es y en qué versión, y el payload lleva solo
-- sus datos.
--
-- Es un detalle de cómo se guarda: al resto de la app le llegan los tipos de
-- "Repartix.Evento", que pueden cambiar como cualquier otro. Lo que está acá es
-- lo guardado, y no cambia: los nombres de tipo (@pago.editado.v1@) y los de
-- los campos y constructores de los tipos de este módulo son las claves del
-- JSON. Si cambia el dominio, se ajusta la conversión. Si un evento tiene que
-- guardar otra cosa, se agrega su versión siguiente al lado (por ejemplo
-- @EdicionDePagoV2@ para @pago.editado.v2@), se escribe esa, y la anterior se
-- sigue leyendo y se convierte a lo de ahora. Los montos van en unidades
-- mínimas de la moneda que el mismo evento dice.
module Repartix.Persistence.EventoGuardado (
  entidadesDeEvento,
  leerEvento,
  payloadDeEvento,
  tipoDeEvento,
) where

import Data.Aeson (FromJSON (..), ToJSON (..), Value)
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.Time (Day)
import Protolude

import Repartix.Deudas qualified as D
import Repartix.Evento qualified as E
import Repartix.Moneda (Moneda, escalaDe)
import Repartix.Monto (Monto, mantisaEn, mkMonto)
import Repartix.Participante (ParticipanteId (..), participanteId2ULID)
import Repartix.ULID (ULID)

tipoDeEvento :: E.TipoEvento -> Text
tipoDeEvento = \case
  E.GrupoCreado _ -> "grupo.creado.v1"
  E.GrupoEditado _ -> "grupo.editado.v1"
  E.GrupoCongelado -> "grupo.congelado.v1"
  E.GrupoDescongelado -> "grupo.descongelado.v1"
  E.ParticipanteAgregado _ -> "participante.agregado.v1"
  E.ParticipanteEditado _ -> "participante.editado.v1"
  E.ParticipanteBorrado _ -> "participante.borrado.v1"
  E.ParticipanteReclamado _ -> "participante.reclamado.v1"
  E.ParticipanteLiberado _ -> "participante.liberado.v1"
  E.PagoCreado _ -> "pago.creado.v1"
  E.PagoEditado _ -> "pago.editado.v1"
  E.PagoBorrado _ -> "pago.borrado.v1"
  E.ItemReclamado _ -> "repartija.item_reclamado.v1"
  E.ReclamoDeItemQuitado _ -> "repartija.reclamo_quitado.v1"
  E.NoConsumioMarcado _ -> "repartija.no_consumio_marcado.v1"
  E.NoConsumioDesmarcado _ -> "repartija.no_consumio_desmarcado.v1"
  E.RepartijaEditada _ -> "repartija.editada.v1"
  E.TasasDeCambioActualizadas _ -> "tasas_de_cambio.actualizadas.v1"
  E.TransferenciaCreada _ -> "transferencia.creada.v1"
  E.TransferenciaEditada _ -> "transferencia.editada.v1"
  E.TransferenciaSaldada _ -> "transferencia.saldada.v1"
  E.TransferenciaDesaldada _ -> "transferencia.desaldada.v1"
  E.TransferenciaBorrada _ -> "transferencia.borrada.v1"

-- | Las entidades a las que afecta el evento, de la más general a la más
-- específica, para la columna @entidades@: lo de un item también es de su
-- repartija y de su gasto, así el historial de cualquiera de ellos lo muestra.
entidadesDeEvento :: ULID -> E.TipoEvento -> [ULID]
entidadesDeEvento grupoId =
  ordNub . \case
    E.GrupoCreado _ -> [grupoId]
    E.GrupoEditado _ -> [grupoId]
    E.GrupoCongelado -> [grupoId]
    E.GrupoDescongelado -> [grupoId]
    E.TasasDeCambioActualizadas _ -> [grupoId]
    E.ParticipanteAgregado a -> [a.participante.id]
    E.ParticipanteEditado e -> [e.participante.id]
    E.ParticipanteBorrado p -> [p.id]
    E.ParticipanteReclamado r -> [r.participante.id]
    E.ParticipanteLiberado r -> [r.participante.id]
    E.PagoCreado p -> [p.id]
    E.PagoEditado e -> [e.pago.id]
    E.PagoBorrado p -> [p.id]
    E.ItemReclamado r -> [r.pago.id, r.repartija, r.item.id]
    E.ReclamoDeItemQuitado r -> [r.pago.id, r.repartija, r.item.id]
    E.NoConsumioMarcado r -> [r.pago.id, r.repartija]
    E.NoConsumioDesmarcado r -> [r.pago.id, r.repartija]
    E.RepartijaEditada e -> [e.pago.id, e.repartija] <> fmap (.id) (itemsDeLaAccion e.accion)
    E.TransferenciaCreada t -> [t.id]
    E.TransferenciaEditada e -> [e.transferencia.id]
    E.TransferenciaSaldada t -> [t.id]
    E.TransferenciaDesaldada t -> [t.id]
    E.TransferenciaBorrada t -> [t.id]
  where
    itemsDeLaAccion = \case
      E.UnidadesAgregadas item _ -> [item]
      E.UnidadesQuitadas item _ -> [item]
      E.UnidadesSeparadas item _ nuevo -> [item, nuevo]
      E.RepartidoProporcionalmente item -> [item]
      E.ItemAgregado item _ _ -> [item]
      E.ItemsUnidos item otro _ -> [item, otro]

payloadDeEvento :: E.TipoEvento -> Value
payloadDeEvento = \case
  E.GrupoCreado d -> Aeson.toJSON (desdeDatosDeGrupo d)
  E.GrupoEditado d -> Aeson.toJSON (desdeEdicionDeGrupo d)
  E.GrupoCongelado -> sinDatos
  E.GrupoDescongelado -> sinDatos
  E.ParticipanteAgregado d -> Aeson.toJSON (desdeAltaDeParticipante d)
  E.ParticipanteEditado d -> Aeson.toJSON (desdeEdicionDeParticipante d)
  E.ParticipanteBorrado d -> Aeson.toJSON (desdeRefParticipante d)
  E.ParticipanteReclamado d -> Aeson.toJSON (desdeReclamoDeParticipante d)
  E.ParticipanteLiberado d -> Aeson.toJSON (desdeReclamoDeParticipante d)
  E.PagoCreado d -> Aeson.toJSON (desdeDatosDePago d)
  E.PagoEditado d -> Aeson.toJSON (desdeEdicionDePago d)
  E.PagoBorrado d -> Aeson.toJSON (desdeDatosDePago d)
  E.ItemReclamado d -> Aeson.toJSON (desdeReclamoDeItem d)
  E.ReclamoDeItemQuitado d -> Aeson.toJSON (desdeReclamoDeItem d)
  E.NoConsumioMarcado d -> Aeson.toJSON (desdeReclamoDeNoConsumio d)
  E.NoConsumioDesmarcado d -> Aeson.toJSON (desdeReclamoDeNoConsumio d)
  E.RepartijaEditada d -> Aeson.toJSON (desdeEdicionDeRepartija d)
  E.TasasDeCambioActualizadas d -> Aeson.toJSON (desdeCambioDeTasas d)
  E.TransferenciaCreada d -> Aeson.toJSON (desdeDatosDeTransferencia d)
  E.TransferenciaEditada d -> Aeson.toJSON (desdeEdicionDeTransferencia d)
  E.TransferenciaSaldada d -> Aeson.toJSON (desdeDatosDeTransferencia d)
  E.TransferenciaDesaldada d -> Aeson.toJSON (desdeDatosDeTransferencia d)
  E.TransferenciaBorrada d -> Aeson.toJSON (desdeDatosDeTransferencia d)
  where
    sinDatos = Aeson.object []

leerEvento :: Text -> Value -> Either Text E.TipoEvento
leerEvento tipo payload = case tipo of
  "grupo.creado.v1" -> E.GrupoCreado . aDatosDeGrupo <$> datos
  "grupo.editado.v1" -> E.GrupoEditado . aEdicionDeGrupo <$> datos
  "grupo.congelado.v1" -> pure E.GrupoCongelado
  "grupo.descongelado.v1" -> pure E.GrupoDescongelado
  "participante.agregado.v1" -> E.ParticipanteAgregado . aAltaDeParticipante <$> datos
  "participante.editado.v1" -> E.ParticipanteEditado . aEdicionDeParticipante <$> datos
  "participante.borrado.v1" -> E.ParticipanteBorrado . aRefParticipante <$> datos
  "participante.reclamado.v1" -> E.ParticipanteReclamado . aReclamoDeParticipante <$> datos
  "participante.liberado.v1" -> E.ParticipanteLiberado . aReclamoDeParticipante <$> datos
  "pago.creado.v1" -> E.PagoCreado . aDatosDePago <$> datos
  "pago.editado.v1" -> E.PagoEditado <$> (aEdicionDePago =<< datos)
  "pago.borrado.v1" -> E.PagoBorrado . aDatosDePago <$> datos
  "repartija.item_reclamado.v1" -> E.ItemReclamado . aReclamoDeItem <$> datos
  "repartija.reclamo_quitado.v1" -> E.ReclamoDeItemQuitado . aReclamoDeItem <$> datos
  "repartija.no_consumio_marcado.v1" -> E.NoConsumioMarcado . aReclamoDeNoConsumio <$> datos
  "repartija.no_consumio_desmarcado.v1" -> E.NoConsumioDesmarcado . aReclamoDeNoConsumio <$> datos
  "repartija.editada.v1" -> E.RepartijaEditada . aEdicionDeRepartija <$> datos
  "tasas_de_cambio.actualizadas.v1" -> E.TasasDeCambioActualizadas . aCambioDeTasas <$> datos
  "transferencia.creada.v1" -> E.TransferenciaCreada . aDatosDeTransferencia <$> datos
  "transferencia.editada.v1" -> E.TransferenciaEditada . aEdicionDeTransferencia <$> datos
  "transferencia.saldada.v1" -> E.TransferenciaSaldada . aDatosDeTransferencia <$> datos
  "transferencia.desaldada.v1" -> E.TransferenciaDesaldada . aDatosDeTransferencia <$> datos
  "transferencia.borrada.v1" -> E.TransferenciaBorrada . aDatosDeTransferencia <$> datos
  _ -> Left ("tipo de evento desconocido: " <> tipo)
  where
    datos :: (FromJSON a) => Either Text a
    datos = first toS (Aeson.parseEither Aeson.parseJSON payload)

newtype ComoSeGuarda a = ComoSeGuarda a

opciones :: Aeson.Options
opciones =
  Aeson.defaultOptions
    { Aeson.allNullaryToStringTag = True
    , Aeson.omitNothingFields = False
    , Aeson.allowOmittedFields = True
    , Aeson.sumEncoding = Aeson.ObjectWithSingleField
    , Aeson.unwrapUnaryRecords = True
    , Aeson.tagSingleConstructors = False
    , Aeson.rejectUnknownFields = False
    }

instance (Generic a, Aeson.GToJSON' Aeson.Value Aeson.Zero (Rep a)) => ToJSON (ComoSeGuarda a) where
  toJSON (ComoSeGuarda a) = Aeson.genericToJSON opciones a

instance (Generic a, Aeson.GFromJSON Aeson.Zero (Rep a)) => FromJSON (ComoSeGuarda a) where
  parseJSON = fmap ComoSeGuarda . Aeson.genericParseJSON opciones

data Cambio a = Cambio
  { antes :: a
  , despues :: a
  }
  deriving (Generic)

deriving via (ComoSeGuarda (Cambio a)) instance (ToJSON a) => ToJSON (Cambio a)

deriving via (ComoSeGuarda (Cambio a)) instance (FromJSON a) => FromJSON (Cambio a)

data RefParticipante = RefParticipante
  { id :: ULID
  , nombre :: Text
  }
  deriving (Generic)
  deriving (ToJSON, FromJSON) via (ComoSeGuarda RefParticipante)

data RefPago = RefPago
  { id :: ULID
  , nombre :: Text
  , moneda :: Moneda
  }
  deriving (Generic)
  deriving (ToJSON, FromJSON) via (ComoSeGuarda RefPago)

data RefItem = RefItem
  { id :: ULID
  , nombre :: Text
  }
  deriving (Generic)
  deriving (ToJSON, FromJSON) via (ComoSeGuarda RefItem)

data AltaDeParticipante = AltaDeParticipante
  { participante :: RefParticipante
  , userId :: Maybe ULID
  }
  deriving (Generic)
  deriving (ToJSON, FromJSON) via (ComoSeGuarda AltaDeParticipante)

data DatosDeGrupo = DatosDeGrupo
  { nombre :: Text
  , monedaPorDefecto :: Moneda
  , participantes :: [AltaDeParticipante]
  }
  deriving (Generic)
  deriving (ToJSON, FromJSON) via (ComoSeGuarda DatosDeGrupo)

data EdicionDeGrupo = EdicionDeGrupo
  { nombre :: Maybe (Cambio Text)
  , monedaPorDefecto :: Maybe (Cambio Moneda)
  }
  deriving (Generic)
  deriving (ToJSON, FromJSON) via (ComoSeGuarda EdicionDeGrupo)

data EdicionDeParticipante = EdicionDeParticipante
  { participante :: RefParticipante
  , nombre :: Maybe (Cambio Text)
  , cambiaronDatosDeCobro :: Bool
  }
  deriving (Generic)
  deriving (ToJSON, FromJSON) via (ComoSeGuarda EdicionDeParticipante)

data ReclamoDeParticipante = ReclamoDeParticipante
  { participante :: RefParticipante
  , userId :: ULID
  }
  deriving (Generic)
  deriving (ToJSON, FromJSON) via (ComoSeGuarda ReclamoDeParticipante)

data PagadoYConsumidoDeParticipante = PagadoYConsumidoDeParticipante
  { participante :: ULID
  , pagado :: Integer
  , consumido :: Integer
  }
  deriving (Generic)
  deriving (ToJSON, FromJSON) via (ComoSeGuarda PagadoYConsumidoDeParticipante)

data DatosDePago = DatosDePago
  { id :: ULID
  , nombre :: Text
  , monto :: Integer
  , moneda :: Moneda
  , fecha :: Day
  , pagadoYConsumido :: [PagadoYConsumidoDeParticipante]
  }
  deriving (Generic)
  deriving (ToJSON, FromJSON) via (ComoSeGuarda DatosDePago)

data Parte = Parte
  { participante :: ULID
  , montoFijo :: Maybe Integer
  , cuota :: Maybe Integer
  }
  deriving (Generic)
  deriving (ToJSON, FromJSON) via (ComoSeGuarda Parte)

data Distribucion
  = DistribucionPorPartes [Parte]
  | DistribucionPorRepartija
  deriving (Generic)
  deriving (ToJSON, FromJSON) via (ComoSeGuarda Distribucion)

data CambioDePagadoYConsumido = CambioDePagadoYConsumido
  { participante :: ULID
  , pagado :: Maybe (Cambio Integer)
  , consumido :: Maybe (Cambio Integer)
  }
  deriving (Generic)
  deriving (ToJSON, FromJSON) via (ComoSeGuarda CambioDePagadoYConsumido)

data EdicionDePago = EdicionDePago
  { pago :: RefPago
  , nombre :: Maybe (Cambio Text)
  , monto :: Maybe (Cambio Integer)
  , moneda :: Maybe (Cambio Moneda)
  , fecha :: Maybe (Cambio Day)
  , pagadores :: Maybe (Cambio Distribucion)
  , deudores :: Maybe (Cambio Distribucion)
  , pagadoYConsumido :: [CambioDePagadoYConsumido]
  , participantes :: [ULID]
  }
  deriving (Generic)
  deriving (ToJSON, FromJSON) via (ComoSeGuarda EdicionDePago)

data ReclamoDeItem = ReclamoDeItem
  { pago :: RefPago
  , repartija :: ULID
  , item :: RefItem
  , participante :: ULID
  , cantidad :: Maybe Int
  , pagadoYConsumido :: [CambioDePagadoYConsumido]
  }
  deriving (Generic)
  deriving (ToJSON, FromJSON) via (ComoSeGuarda ReclamoDeItem)

data ReclamoDeNoConsumio = ReclamoDeNoConsumio
  { pago :: RefPago
  , repartija :: ULID
  , participante :: ULID
  , pagadoYConsumido :: [CambioDePagadoYConsumido]
  }
  deriving (Generic)
  deriving (ToJSON, FromJSON) via (ComoSeGuarda ReclamoDeNoConsumio)

data AccionEnRepartija
  = UnidadesAgregadas RefItem Int
  | UnidadesQuitadas RefItem Int
  | UnidadesSeparadas RefItem Int RefItem
  | RepartidoProporcionalmente RefItem
  | ItemAgregado RefItem Integer Int
  | ItemsUnidos RefItem RefItem Text
  deriving (Generic)
  deriving (ToJSON, FromJSON) via (ComoSeGuarda AccionEnRepartija)

data EdicionDeRepartija = EdicionDeRepartija
  { pago :: RefPago
  , repartija :: ULID
  , accion :: AccionEnRepartija
  , pagadoYConsumido :: [CambioDePagadoYConsumido]
  }
  deriving (Generic)
  deriving (ToJSON, FromJSON) via (ComoSeGuarda EdicionDeRepartija)

data Tasa = Tasa
  { unaMoneda :: Moneda
  , otraMoneda :: Moneda
  , unMonto :: Integer
  , otroMonto :: Integer
  }
  deriving (Generic)
  deriving (ToJSON, FromJSON) via (ComoSeGuarda Tasa)

data CambioDeTasas = CambioDeTasas
  { moneda :: Moneda
  , tasas :: [Tasa]
  }
  deriving (Generic)
  deriving (ToJSON, FromJSON) via (ComoSeGuarda CambioDeTasas)

data DatosDeTransferencia = DatosDeTransferencia
  { id :: ULID
  , from :: ULID
  , to :: ULID
  , monto :: Integer
  , moneda :: Moneda
  }
  deriving (Generic)
  deriving (ToJSON, FromJSON) via (ComoSeGuarda DatosDeTransferencia)

data EdicionDeTransferencia = EdicionDeTransferencia
  { transferencia :: DatosDeTransferencia
  , from :: Maybe (Cambio ULID)
  , to :: Maybe (Cambio ULID)
  , monto :: Maybe (Cambio Integer)
  , moneda :: Maybe (Cambio Moneda)
  }
  deriving (Generic)
  deriving (ToJSON, FromJSON) via (ComoSeGuarda EdicionDeTransferencia)

unidadesEn :: Moneda -> Monto -> Integer
unidadesEn moneda = mantisaEn (escalaDe moneda)

montoEn :: Moneda -> Integer -> Monto
montoEn moneda = mkMonto (escalaDe moneda)

desdeCambio :: (a -> b) -> E.Cambio a -> Cambio b
desdeCambio f c = Cambio{antes = f c.antes, despues = f c.despues}

aCambio :: (a -> b) -> Cambio a -> E.Cambio b
aCambio f c = E.Cambio{E.antes = f c.antes, E.despues = f c.despues}

desdeCambioDeMonto :: E.Cambio Moneda -> E.Cambio Monto -> Cambio Integer
desdeCambioDeMonto monedas c = Cambio{antes = unidadesEn monedas.antes c.antes, despues = unidadesEn monedas.despues c.despues}

aCambioDeMonto :: E.Cambio Moneda -> Cambio Integer -> E.Cambio Monto
aCambioDeMonto monedas c = E.Cambio{E.antes = montoEn monedas.antes c.antes, E.despues = montoEn monedas.despues c.despues}

monedasDe :: Moneda -> Maybe (E.Cambio Moneda) -> E.Cambio Moneda
monedasDe actual = fromMaybe E.Cambio{E.antes = actual, E.despues = actual}

siempre :: Moneda -> E.Cambio Moneda
siempre moneda = monedasDe moneda Nothing

desdeRefParticipante :: E.RefParticipante -> RefParticipante
desdeRefParticipante r = RefParticipante{id = r.id, nombre = r.nombre}

aRefParticipante :: RefParticipante -> E.RefParticipante
aRefParticipante r = E.RefParticipante{E.id = r.id, E.nombre = r.nombre}

desdeRefPago :: E.RefPago -> RefPago
desdeRefPago r = RefPago{id = r.id, nombre = r.nombre, moneda = r.moneda}

aRefPago :: RefPago -> E.RefPago
aRefPago r = E.RefPago{E.id = r.id, E.nombre = r.nombre, E.moneda = r.moneda}

desdeRefItem :: E.RefItem -> RefItem
desdeRefItem r = RefItem{id = r.id, nombre = r.nombre}

aRefItem :: RefItem -> E.RefItem
aRefItem r = E.RefItem{E.id = r.id, E.nombre = r.nombre}

desdeAltaDeParticipante :: E.AltaDeParticipante -> AltaDeParticipante
desdeAltaDeParticipante a = AltaDeParticipante{participante = desdeRefParticipante a.participante, userId = a.userId}

aAltaDeParticipante :: AltaDeParticipante -> E.AltaDeParticipante
aAltaDeParticipante a = E.AltaDeParticipante{E.participante = aRefParticipante a.participante, E.userId = a.userId}

desdeDatosDeGrupo :: E.DatosDeGrupo -> DatosDeGrupo
desdeDatosDeGrupo d =
  DatosDeGrupo
    { nombre = d.nombre
    , monedaPorDefecto = d.monedaPorDefecto
    , participantes = fmap desdeAltaDeParticipante d.participantes
    }

aDatosDeGrupo :: DatosDeGrupo -> E.DatosDeGrupo
aDatosDeGrupo d =
  E.DatosDeGrupo
    { E.nombre = d.nombre
    , E.monedaPorDefecto = d.monedaPorDefecto
    , E.participantes = fmap aAltaDeParticipante d.participantes
    }

desdeEdicionDeGrupo :: E.EdicionDeGrupo -> EdicionDeGrupo
desdeEdicionDeGrupo e =
  EdicionDeGrupo
    { nombre = desdeCambio identity <$> e.nombre
    , monedaPorDefecto = desdeCambio identity <$> e.monedaPorDefecto
    }

aEdicionDeGrupo :: EdicionDeGrupo -> E.EdicionDeGrupo
aEdicionDeGrupo e =
  E.EdicionDeGrupo
    { E.nombre = aCambio identity <$> e.nombre
    , E.monedaPorDefecto = aCambio identity <$> e.monedaPorDefecto
    }

desdeEdicionDeParticipante :: E.EdicionDeParticipante -> EdicionDeParticipante
desdeEdicionDeParticipante e =
  EdicionDeParticipante
    { participante = desdeRefParticipante e.participante
    , nombre = desdeCambio identity <$> e.nombre
    , cambiaronDatosDeCobro = e.cambiaronDatosDeCobro
    }

aEdicionDeParticipante :: EdicionDeParticipante -> E.EdicionDeParticipante
aEdicionDeParticipante e =
  E.EdicionDeParticipante
    { E.participante = aRefParticipante e.participante
    , E.nombre = aCambio identity <$> e.nombre
    , E.cambiaronDatosDeCobro = e.cambiaronDatosDeCobro
    }

desdeReclamoDeParticipante :: E.ReclamoDeParticipante -> ReclamoDeParticipante
desdeReclamoDeParticipante r = ReclamoDeParticipante{participante = desdeRefParticipante r.participante, userId = r.userId}

aReclamoDeParticipante :: ReclamoDeParticipante -> E.ReclamoDeParticipante
aReclamoDeParticipante r = E.ReclamoDeParticipante{E.participante = aRefParticipante r.participante, E.userId = r.userId}

desdePagadoYConsumido :: Moneda -> E.PagadoYConsumidoDeParticipante -> PagadoYConsumidoDeParticipante
desdePagadoYConsumido moneda p =
  PagadoYConsumidoDeParticipante
    { participante = p.participante
    , pagado = unidadesEn moneda p.pagado
    , consumido = unidadesEn moneda p.consumido
    }

aPagadoYConsumido :: Moneda -> PagadoYConsumidoDeParticipante -> E.PagadoYConsumidoDeParticipante
aPagadoYConsumido moneda p =
  E.PagadoYConsumidoDeParticipante
    { E.participante = p.participante
    , E.pagado = montoEn moneda p.pagado
    , E.consumido = montoEn moneda p.consumido
    }

desdeDatosDePago :: E.DatosDePago -> DatosDePago
desdeDatosDePago d =
  DatosDePago
    { id = d.id
    , nombre = d.nombre
    , monto = unidadesEn d.moneda d.monto
    , moneda = d.moneda
    , fecha = d.fecha
    , pagadoYConsumido = fmap (desdePagadoYConsumido d.moneda) d.pagadoYConsumido
    }

aDatosDePago :: DatosDePago -> E.DatosDePago
aDatosDePago d =
  E.DatosDePago
    { E.id = d.id
    , E.nombre = d.nombre
    , E.monto = montoEn d.moneda d.monto
    , E.moneda = d.moneda
    , E.fecha = d.fecha
    , E.pagadoYConsumido = fmap (aPagadoYConsumido d.moneda) d.pagadoYConsumido
    }

desdeParte :: Moneda -> D.Parte -> Parte
desdeParte moneda = \case
  D.MontoFijo monto p -> Parte{participante = participanteId2ULID p, montoFijo = Just (unidadesEn moneda monto), cuota = Nothing}
  D.Ponderado cuota p -> Parte{participante = participanteId2ULID p, montoFijo = Nothing, cuota = Just cuota}
  D.PonderadoYMontoFijo monto cuota p -> Parte{participante = participanteId2ULID p, montoFijo = Just (unidadesEn moneda monto), cuota = Just cuota}

aParte :: Moneda -> Parte -> Either Text D.Parte
aParte moneda p = case (montoEn moneda <$> p.montoFijo, p.cuota) of
  (Just monto, Nothing) -> Right (D.MontoFijo monto participante)
  (Nothing, Just cuota) -> Right (D.Ponderado cuota participante)
  (Just monto, Just cuota) -> Right (D.PonderadoYMontoFijo monto cuota participante)
  (Nothing, Nothing) -> Left "una parte sin monto fijo ni cuota"
  where
    participante = ParticipanteId p.participante

desdeDistribucion :: Moneda -> E.DistribucionDeEvento -> Distribucion
desdeDistribucion moneda = \case
  E.DistribucionPorPartes partes -> DistribucionPorPartes (fmap (desdeParte moneda) partes)
  E.DistribucionPorRepartija -> DistribucionPorRepartija

aDistribucion :: Moneda -> Distribucion -> Either Text E.DistribucionDeEvento
aDistribucion moneda = \case
  DistribucionPorPartes partes -> E.DistribucionPorPartes <$> traverse (aParte moneda) partes
  DistribucionPorRepartija -> Right E.DistribucionPorRepartija

desdeCambioDeDistribucion :: E.Cambio Moneda -> E.Cambio E.DistribucionDeEvento -> Cambio Distribucion
desdeCambioDeDistribucion monedas c =
  Cambio{antes = desdeDistribucion monedas.antes c.antes, despues = desdeDistribucion monedas.despues c.despues}

aCambioDeDistribucion :: E.Cambio Moneda -> Cambio Distribucion -> Either Text (E.Cambio E.DistribucionDeEvento)
aCambioDeDistribucion monedas c = do
  antes <- aDistribucion monedas.antes c.antes
  despues <- aDistribucion monedas.despues c.despues
  pure E.Cambio{E.antes = antes, E.despues = despues}

desdeCambioDePagadoYConsumido :: E.Cambio Moneda -> E.CambioDePagadoYConsumido -> CambioDePagadoYConsumido
desdeCambioDePagadoYConsumido monedas c =
  CambioDePagadoYConsumido
    { participante = c.participante
    , pagado = desdeCambioDeMonto monedas <$> c.pagado
    , consumido = desdeCambioDeMonto monedas <$> c.consumido
    }

aCambioDePagadoYConsumido :: E.Cambio Moneda -> CambioDePagadoYConsumido -> E.CambioDePagadoYConsumido
aCambioDePagadoYConsumido monedas c =
  E.CambioDePagadoYConsumido
    { E.participante = c.participante
    , E.pagado = aCambioDeMonto monedas <$> c.pagado
    , E.consumido = aCambioDeMonto monedas <$> c.consumido
    }

desdeEdicionDePago :: E.EdicionDePago -> EdicionDePago
desdeEdicionDePago e =
  EdicionDePago
    { pago = desdeRefPago e.pago
    , nombre = desdeCambio identity <$> e.nombre
    , monto = desdeCambioDeMonto monedas <$> e.monto
    , moneda = desdeCambio identity <$> e.moneda
    , fecha = desdeCambio identity <$> e.fecha
    , pagadores = desdeCambioDeDistribucion monedas <$> e.pagadores
    , deudores = desdeCambioDeDistribucion monedas <$> e.deudores
    , pagadoYConsumido = fmap (desdeCambioDePagadoYConsumido monedas) e.pagadoYConsumido
    , participantes = e.participantes
    }
  where
    monedas = monedasDe e.pago.moneda e.moneda

aEdicionDePago :: EdicionDePago -> Either Text E.EdicionDePago
aEdicionDePago e = do
  pagadores <- traverse (aCambioDeDistribucion monedas) e.pagadores
  deudores <- traverse (aCambioDeDistribucion monedas) e.deudores
  pure
    E.EdicionDePago
      { E.pago = aRefPago e.pago
      , E.nombre = aCambio identity <$> e.nombre
      , E.monto = aCambioDeMonto monedas <$> e.monto
      , E.moneda = cambioDeMoneda
      , E.fecha = aCambio identity <$> e.fecha
      , E.pagadores = pagadores
      , E.deudores = deudores
      , E.pagadoYConsumido = fmap (aCambioDePagadoYConsumido monedas) e.pagadoYConsumido
      , E.participantes = e.participantes
      }
  where
    cambioDeMoneda = aCambio identity <$> e.moneda
    monedas = monedasDe e.pago.moneda cambioDeMoneda

desdeReclamoDeItem :: E.ReclamoDeItem -> ReclamoDeItem
desdeReclamoDeItem r =
  ReclamoDeItem
    { pago = desdeRefPago r.pago
    , repartija = r.repartija
    , item = desdeRefItem r.item
    , participante = r.participante
    , cantidad = r.cantidad
    , pagadoYConsumido = fmap (desdeCambioDePagadoYConsumido (siempre r.pago.moneda)) r.pagadoYConsumido
    }

aReclamoDeItem :: ReclamoDeItem -> E.ReclamoDeItem
aReclamoDeItem r =
  E.ReclamoDeItem
    { E.pago = aRefPago r.pago
    , E.repartija = r.repartija
    , E.item = aRefItem r.item
    , E.participante = r.participante
    , E.cantidad = r.cantidad
    , E.pagadoYConsumido = fmap (aCambioDePagadoYConsumido (siempre r.pago.moneda)) r.pagadoYConsumido
    }

desdeReclamoDeNoConsumio :: E.ReclamoDeNoConsumio -> ReclamoDeNoConsumio
desdeReclamoDeNoConsumio r =
  ReclamoDeNoConsumio
    { pago = desdeRefPago r.pago
    , repartija = r.repartija
    , participante = r.participante
    , pagadoYConsumido = fmap (desdeCambioDePagadoYConsumido (siempre r.pago.moneda)) r.pagadoYConsumido
    }

aReclamoDeNoConsumio :: ReclamoDeNoConsumio -> E.ReclamoDeNoConsumio
aReclamoDeNoConsumio r =
  E.ReclamoDeNoConsumio
    { E.pago = aRefPago r.pago
    , E.repartija = r.repartija
    , E.participante = r.participante
    , E.pagadoYConsumido = fmap (aCambioDePagadoYConsumido (siempre r.pago.moneda)) r.pagadoYConsumido
    }

desdeAccion :: Moneda -> E.AccionEnRepartija -> AccionEnRepartija
desdeAccion moneda = \case
  E.UnidadesAgregadas item n -> UnidadesAgregadas (desdeRefItem item) n
  E.UnidadesQuitadas item n -> UnidadesQuitadas (desdeRefItem item) n
  E.UnidadesSeparadas item n nuevo -> UnidadesSeparadas (desdeRefItem item) n (desdeRefItem nuevo)
  E.RepartidoProporcionalmente item -> RepartidoProporcionalmente (desdeRefItem item)
  E.ItemAgregado item monto n -> ItemAgregado (desdeRefItem item) (unidadesEn moneda monto) n
  E.ItemsUnidos item otro nombre -> ItemsUnidos (desdeRefItem item) (desdeRefItem otro) nombre

aAccion :: Moneda -> AccionEnRepartija -> E.AccionEnRepartija
aAccion moneda = \case
  UnidadesAgregadas item n -> E.UnidadesAgregadas (aRefItem item) n
  UnidadesQuitadas item n -> E.UnidadesQuitadas (aRefItem item) n
  UnidadesSeparadas item n nuevo -> E.UnidadesSeparadas (aRefItem item) n (aRefItem nuevo)
  RepartidoProporcionalmente item -> E.RepartidoProporcionalmente (aRefItem item)
  ItemAgregado item monto n -> E.ItemAgregado (aRefItem item) (montoEn moneda monto) n
  ItemsUnidos item otro nombre -> E.ItemsUnidos (aRefItem item) (aRefItem otro) nombre

desdeEdicionDeRepartija :: E.EdicionDeRepartija -> EdicionDeRepartija
desdeEdicionDeRepartija e =
  EdicionDeRepartija
    { pago = desdeRefPago e.pago
    , repartija = e.repartija
    , accion = desdeAccion e.pago.moneda e.accion
    , pagadoYConsumido = fmap (desdeCambioDePagadoYConsumido (siempre e.pago.moneda)) e.pagadoYConsumido
    }

aEdicionDeRepartija :: EdicionDeRepartija -> E.EdicionDeRepartija
aEdicionDeRepartija e =
  E.EdicionDeRepartija
    { E.pago = aRefPago e.pago
    , E.repartija = e.repartija
    , E.accion = aAccion e.pago.moneda e.accion
    , E.pagadoYConsumido = fmap (aCambioDePagadoYConsumido (siempre e.pago.moneda)) e.pagadoYConsumido
    }

desdeCambioDeTasas :: E.CambioDeTasas -> CambioDeTasas
desdeCambioDeTasas c =
  CambioDeTasas
    { moneda = c.moneda
    , tasas =
        c.tasas
          <&> \t ->
            Tasa
              { unaMoneda = t.unaMoneda
              , otraMoneda = t.otraMoneda
              , unMonto = unidadesEn t.unaMoneda t.unMonto
              , otroMonto = unidadesEn t.otraMoneda t.otroMonto
              }
    }

aCambioDeTasas :: CambioDeTasas -> E.CambioDeTasas
aCambioDeTasas c =
  E.CambioDeTasas
    { E.moneda = c.moneda
    , E.tasas =
        c.tasas
          <&> \t ->
            E.TasaDeEvento
              { E.unaMoneda = t.unaMoneda
              , E.otraMoneda = t.otraMoneda
              , E.unMonto = montoEn t.unaMoneda t.unMonto
              , E.otroMonto = montoEn t.otraMoneda t.otroMonto
              }
    }

desdeDatosDeTransferencia :: E.DatosDeTransferencia -> DatosDeTransferencia
desdeDatosDeTransferencia t =
  DatosDeTransferencia{id = t.id, from = t.from, to = t.to, monto = unidadesEn t.moneda t.monto, moneda = t.moneda}

aDatosDeTransferencia :: DatosDeTransferencia -> E.DatosDeTransferencia
aDatosDeTransferencia t =
  E.DatosDeTransferencia{E.id = t.id, E.from = t.from, E.to = t.to, E.monto = montoEn t.moneda t.monto, E.moneda = t.moneda}

desdeEdicionDeTransferencia :: E.EdicionDeTransferencia -> EdicionDeTransferencia
desdeEdicionDeTransferencia e =
  EdicionDeTransferencia
    { transferencia = desdeDatosDeTransferencia e.transferencia
    , from = desdeCambio identity <$> e.from
    , to = desdeCambio identity <$> e.to
    , monto = desdeCambioDeMonto (monedasDe e.transferencia.moneda e.moneda) <$> e.monto
    , moneda = desdeCambio identity <$> e.moneda
    }

aEdicionDeTransferencia :: EdicionDeTransferencia -> E.EdicionDeTransferencia
aEdicionDeTransferencia e =
  E.EdicionDeTransferencia
    { E.transferencia = aDatosDeTransferencia e.transferencia
    , E.from = aCambio identity <$> e.from
    , E.to = aCambio identity <$> e.to
    , E.monto = aCambioDeMonto (monedasDe e.transferencia.moneda cambioDeMoneda) <$> e.monto
    , E.moneda = cambioDeMoneda
    }
  where
    cambioDeMoneda = aCambio identity <$> e.moneda
