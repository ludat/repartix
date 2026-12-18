{-# LANGUAGE StrictData #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | Lo que le pasó a un grupo, para mostrarlo en su historial.
--
-- Cada evento lleva una foto de lo necesario para mostrarlo (nombres, montos),
-- porque lo que describe puede no existir más: el evento de un pago borrado
-- tiene que poder decir qué pago era sin ir a buscarlo a @pagos@.
--
-- El JSON de 'TipoEvento' es lo que se guarda en @eventos_grupo.payload@, así
-- que los nombres de constructores y de campos son un formato persistido:
-- renombrarlos rompe la lectura de los eventos viejos. Agregar constructores o
-- campos 'Maybe' es seguro. @EventoSpec@ fija el encoding.
module Repartix.Evento (
  AccionEnRepartija (..),
  Actor (..),
  Cambio (..),
  CambioDeTasas (..),
  DatosDeGrupo (..),
  DatosDePago (..),
  DatosDeTransferencia (..),
  EdicionDeGrupo (..),
  CambioDeReparto (..),
  EdicionDePago (..),
  EdicionDeParticipante (..),
  EdicionDeRepartija (..),
  EdicionDeTransferencia (..),
  EventoGuardado (..),
  Interesados (..),
  Novedades (..),
  RepartoDeParticipante (..),
  PaginaDeEventos (..),
  ReclamoDeItem (..),
  ReclamoDeNoConsumio (..),
  AltaDeParticipante (..),
  ReclamoDeParticipante (..),
  RefItem (..),
  RefPago (..),
  RefParticipante (..),
  TipoEvento (..),
  cambio,
  cambiosDeReparto,
  datosDePago,
  datosDeTransferencia,
  edicionDeGrupo,
  edicionDePago,
  edicionDeParticipante,
  edicionDeRepartija,
  edicionDeTransferencia,
  entidadDeEvento,
  interesados,
  nombreDeEvento,
  repartoDePago,
  refItem,
  refPago,
  actorReclamado,
  altaDeParticipante,
  reclamoDeItem,
  reclamoDeNoConsumio,
  reclamoDeParticipante,
  refParticipante,
  sinActor,
) where

import Data.Map.Strict qualified as Map
import Data.Time (Day, UTCTime)
import Elm.Derive qualified as Elm

import Preludat
import Repartix.AccionDeRepartija (AccionDeRepartija (..))
import Repartix.Core (Grupo (..), Pago (..), ResumenGasto (..), getResumenGasto)
import Repartix.Deudas (Transferencia (..))
import Repartix.Moneda (Moneda)
import Repartix.Monto (Monto)
import Repartix.Netos (comoPorParticipante)
import Repartix.Participante (Participante (..), ParticipanteId, participanteId2ULID)
import Repartix.PorParticipante qualified as PorParticipante
import Repartix.Repartija (Repartija (..), RepartijaClaim (..), RepartijaItem (..))
import Repartix.TasaDeCambio (TasaDeCambio)
import Repartix.ULID (ULID)
import Repartix.User (User (..))

data TipoEvento
  = GrupoCreado DatosDeGrupo
  | GrupoEditado EdicionDeGrupo
  | GrupoCongelado
  | GrupoDescongelado
  | ParticipanteAgregado AltaDeParticipante
  | ParticipanteEditado EdicionDeParticipante
  | ParticipanteBorrado RefParticipante
  | ParticipanteReclamado ReclamoDeParticipante
  | ParticipanteLiberado ReclamoDeParticipante
  | PagoCreado DatosDePago
  | PagoEditado EdicionDePago
  | PagoBorrado DatosDePago
  | ItemReclamado ReclamoDeItem
  | ReclamoDeItemQuitado ReclamoDeItem
  | NoConsumioMarcado ReclamoDeNoConsumio
  | NoConsumioDesmarcado ReclamoDeNoConsumio
  | RepartijaEditada EdicionDeRepartija
  | TasasDeCambioActualizadas CambioDeTasas
  | TransferenciaCreada DatosDeTransferencia
  | TransferenciaEditada EdicionDeTransferencia
  | TransferenciaSaldada DatosDeTransferencia
  | TransferenciaDesaldada DatosDeTransferencia
  | TransferenciaBorrada DatosDeTransferencia
  deriving (Show, Eq, Generic)

-- | Quién hizo el cambio. Los dos pueden faltar: casi todas las rutas son
-- anónimas.
data Actor = Actor
  { userId :: Maybe ULID
  -- ^ Solo si vino de la sesión (o del remitente verificado de un mail).
  , participante :: Maybe ULID
  }
  deriving (Show, Eq, Generic)

sinActor :: Actor
sinActor = Actor{userId = Nothing, participante = Nothing}

data EventoGuardado = EventoGuardado
  { id :: ULID
  , actor :: Actor
  , evento :: TipoEvento
  , ocurridoAt :: UTCTime
  }
  deriving (Show, Eq, Generic)

data PaginaDeEventos = PaginaDeEventos
  { eventos :: [EventoGuardado]
  , siguiente :: Maybe ULID
  }
  deriving (Show, Eq, Generic)

data Novedades = Novedades
  { cantidad :: Int
  , ultimoVisto :: Maybe ULID
  }
  deriving (Show, Eq, Generic)

-- | Un valor que cambió. Los campos que no cambiaron van como 'Nothing', así el
-- historial muestra solo lo que se tocó.
data Cambio a = Cambio
  { antes :: a
  , despues :: a
  }
  deriving (Show, Eq, Generic)

data RefParticipante = RefParticipante
  { id :: ULID
  , nombre :: Text
  }
  deriving (Show, Eq, Generic)

data RefPago = RefPago
  { id :: ULID
  , nombre :: Text
  }
  deriving (Show, Eq, Generic)

-- | Un item de una repartija. El id sirve para seguirlo entre eventos; el
-- nombre es el que tenía cuando pasó.
data RefItem = RefItem
  { id :: ULID
  , nombre :: Text
  }
  deriving (Show, Eq, Generic)

data DatosDeGrupo = DatosDeGrupo
  { nombre :: Text
  , monedaPorDefecto :: Moneda
  , participantes :: [AltaDeParticipante]
  }
  deriving (Show, Eq, Generic)

data EdicionDeGrupo = EdicionDeGrupo
  { nombre :: Maybe (Cambio Text)
  , monedaPorDefecto :: Maybe (Cambio Moneda)
  }
  deriving (Show, Eq, Generic)

-- | Los datos de cobro (CBU, alias) no se copian al historial: es información
-- privada que el participante puede querer borrar, y el historial no se borra.
-- Alcanza con saber que cambiaron.
data EdicionDeParticipante = EdicionDeParticipante
  { participante :: RefParticipante
  , nombre :: Maybe (Cambio Text)
  , cambiaronDatosDeCobro :: Bool
  }
  deriving (Show, Eq, Generic)

data AltaDeParticipante = AltaDeParticipante
  { participante :: RefParticipante
  , userId :: Maybe ULID
  }
  deriving (Show, Eq, Generic)

data ReclamoDeParticipante = ReclamoDeParticipante
  { participante :: RefParticipante
  , userId :: ULID
  }
  deriving (Show, Eq, Generic)

data RepartoDeParticipante = RepartoDeParticipante
  { participante :: ULID
  , pagado :: Monto
  , consumido :: Monto
  }
  deriving (Show, Eq, Generic)

data DatosDePago = DatosDePago
  { id :: ULID
  , nombre :: Text
  , monto :: Monto
  , moneda :: Moneda
  , fecha :: Day
  , reparto :: [RepartoDeParticipante]
  }
  deriving (Show, Eq, Generic)

data EdicionDePago = EdicionDePago
  { pago :: RefPago
  , nombre :: Maybe (Cambio Text)
  , monto :: Maybe (Cambio Monto)
  , moneda :: Maybe (Cambio Moneda)
  , fecha :: Maybe (Cambio Day)
  , reparto :: [CambioDeReparto]
  , participantes :: [ULID]
  }
  deriving (Show, Eq, Generic)

data CambioDeReparto = CambioDeReparto
  { participante :: ULID
  , pagado :: Maybe (Cambio Monto)
  , consumido :: Maybe (Cambio Monto)
  }
  deriving (Show, Eq, Generic)

data ReclamoDeItem = ReclamoDeItem
  { pago :: RefPago
  , item :: RefItem
  , participante :: ULID
  , cantidad :: Maybe Int
  , reparto :: [CambioDeReparto]
  }
  deriving (Show, Eq, Generic)

data ReclamoDeNoConsumio = ReclamoDeNoConsumio
  { pago :: RefPago
  , participante :: ULID
  , reparto :: [CambioDeReparto]
  }
  deriving (Show, Eq, Generic)

data EdicionDeRepartija = EdicionDeRepartija
  { pago :: RefPago
  , accion :: AccionEnRepartija
  , reparto :: [CambioDeReparto]
  }
  deriving (Show, Eq, Generic)

-- | Una 'AccionDeRepartija' ya aplicada, con los items por nombre: el texto lo
-- arma el frontend, así se puede cambiar la redacción sin tocar lo guardado.
data AccionEnRepartija
  = UnidadesAgregadas RefItem Int
  | UnidadesQuitadas RefItem Int
  | -- | El item del que salieron, cuántas, y el item nuevo.
    UnidadesSeparadas RefItem Int RefItem
  | -- | El item, que deja de existir: su monto pasa a la propina.
    RepartidoProporcionalmente RefItem
  | -- | El item nuevo, su monto total y sus unidades.
    ItemAgregado RefItem Monto Int
  | -- | El item que queda (con el nombre de antes), el que desaparece y el
    -- nombre que queda.
    ItemsUnidos RefItem RefItem Text
  deriving (Show, Eq, Generic)

data CambioDeTasas = CambioDeTasas
  { moneda :: Moneda
  , tasas :: [TasaDeCambio]
  }
  deriving (Show, Eq, Generic)

data DatosDeTransferencia = DatosDeTransferencia
  { id :: ULID
  , from :: ULID
  , to :: ULID
  , monto :: Monto
  , moneda :: Moneda
  }
  deriving (Show, Eq, Generic)

-- | La transferencia como quedó, más lo que cambió.
data EdicionDeTransferencia = EdicionDeTransferencia
  { transferencia :: DatosDeTransferencia
  , from :: Maybe (Cambio ULID)
  , to :: Maybe (Cambio ULID)
  , monto :: Maybe (Cambio Monto)
  , moneda :: Maybe (Cambio Moneda)
  }
  deriving (Show, Eq, Generic)

-- | El nombre estable del evento, para la columna @tipo@: es lo que se filtra
-- y se cuenta, igual que el nombre de un log.
nombreDeEvento :: TipoEvento -> Text
nombreDeEvento = \case
  GrupoCreado _ -> "grupo.creado"
  GrupoEditado _ -> "grupo.editado"
  GrupoCongelado -> "grupo.congelado"
  GrupoDescongelado -> "grupo.descongelado"
  ParticipanteAgregado _ -> "participante.agregado"
  ParticipanteEditado _ -> "participante.editado"
  ParticipanteBorrado _ -> "participante.borrado"
  ParticipanteReclamado _ -> "participante.reclamado"
  ParticipanteLiberado _ -> "participante.liberado"
  PagoCreado _ -> "pago.creado"
  PagoEditado _ -> "pago.editado"
  PagoBorrado _ -> "pago.borrado"
  ItemReclamado _ -> "repartija.item_reclamado"
  ReclamoDeItemQuitado _ -> "repartija.reclamo_quitado"
  NoConsumioMarcado _ -> "repartija.no_consumio_marcado"
  NoConsumioDesmarcado _ -> "repartija.no_consumio_desmarcado"
  RepartijaEditada _ -> "repartija.editada"
  TasasDeCambioActualizadas _ -> "tasas_de_cambio.actualizadas"
  TransferenciaCreada _ -> "transferencia.creada"
  TransferenciaEditada _ -> "transferencia.editada"
  TransferenciaSaldada _ -> "transferencia.saldada"
  TransferenciaDesaldada _ -> "transferencia.desaldada"
  TransferenciaBorrada _ -> "transferencia.borrada"

-- | Sobre qué entidad es el evento, para la columna @entidad_id@ (el historial
-- de un pago). Todo lo de una repartija cuenta como del pago: es donde se ve.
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

data Interesados
  = TodoElGrupo
  | Algunos [ULID]
  deriving (Show, Eq)

interesados :: TipoEvento -> Interesados
interesados = \case
  GrupoCreado _ -> TodoElGrupo
  GrupoEditado _ -> TodoElGrupo
  GrupoCongelado -> TodoElGrupo
  GrupoDescongelado -> TodoElGrupo
  TasasDeCambioActualizadas _ -> TodoElGrupo
  ParticipanteAgregado a -> algunos [a.participante.id]
  ParticipanteEditado e -> algunos [e.participante.id]
  ParticipanteBorrado p -> algunos [p.id]
  ParticipanteReclamado r -> algunos [r.participante.id]
  ParticipanteLiberado r -> algunos [r.participante.id]
  PagoCreado p -> algunos (fmap (.participante) p.reparto)
  PagoBorrado p -> algunos (fmap (.participante) p.reparto)
  PagoEditado e
    | isJust e.nombre || isJust e.monto || isJust e.moneda || isJust e.fecha -> algunos e.participantes
    | otherwise -> algunos (deReparto e.reparto)
  ItemReclamado r -> algunos (r.participante : deReparto r.reparto)
  ReclamoDeItemQuitado r -> algunos (r.participante : deReparto r.reparto)
  NoConsumioMarcado r -> algunos (r.participante : deReparto r.reparto)
  NoConsumioDesmarcado r -> algunos (r.participante : deReparto r.reparto)
  RepartijaEditada e -> algunos (deReparto e.reparto)
  TransferenciaCreada t -> algunos (deTransferencia t)
  TransferenciaEditada e ->
    algunos
      $ deTransferencia e.transferencia
      <> foldMap (\c -> [c.antes]) e.from
      <> foldMap (\c -> [c.antes]) e.to
  TransferenciaSaldada t -> algunos (deTransferencia t)
  TransferenciaDesaldada t -> algunos (deTransferencia t)
  TransferenciaBorrada t -> algunos (deTransferencia t)
  where
    algunos :: [ULID] -> Interesados
    algunos = Algunos . sort . ordNub

    deReparto :: [CambioDeReparto] -> [ULID]
    deReparto = fmap (.participante)

    deTransferencia :: DatosDeTransferencia -> [ULID]
    deTransferencia t = [t.from, t.to]

cambio :: (Eq a) => a -> a -> Maybe (Cambio a)
cambio antes despues
  | antes == despues = Nothing
  | otherwise = Just Cambio{antes, despues}

refParticipante :: Participante -> RefParticipante
refParticipante p = RefParticipante{id = p.id, nombre = p.nombre}

altaDeParticipante :: Participante -> AltaDeParticipante
altaDeParticipante p =
  AltaDeParticipante{participante = refParticipante p, userId = fmap (.id) p.user}

refPago :: Pago -> RefPago
refPago p = RefPago{id = p.pagoId, nombre = p.nombre}

refItem :: RepartijaItem -> RefItem
refItem i = RefItem{id = i.id, nombre = i.nombre}

actorReclamado :: ULID -> Participante -> Actor
actorReclamado userId participante =
  Actor{userId = Just userId, participante = Just participante.id}

reclamoDeParticipante :: ULID -> Participante -> ReclamoDeParticipante
reclamoDeParticipante userId participante =
  ReclamoDeParticipante{participante = refParticipante participante, userId}

reclamoDeItem :: Pago -> Repartija -> [CambioDeReparto] -> RepartijaClaim -> ReclamoDeItem
reclamoDeItem pago repartija reparto claim =
  ReclamoDeItem
    { pago = refPago pago
    , item =
        repartija.items
          & find (\item -> item.id == claim.itemId)
          & maybe RefItem{id = claim.itemId, nombre = "?"} refItem
    , participante = participanteId2ULID claim.participante
    , cantidad = claim.cantidad
    , reparto
    }

reclamoDeNoConsumio :: Pago -> [CambioDeReparto] -> ParticipanteId -> ReclamoDeNoConsumio
reclamoDeNoConsumio pago reparto participanteId =
  ReclamoDeNoConsumio
    { pago = refPago pago
    , participante = participanteId2ULID participanteId
    , reparto
    }

datosDePago :: Pago -> DatosDePago
datosDePago p =
  DatosDePago
    { id = p.pagoId
    , nombre = p.nombre
    , monto = p.monto
    , moneda = p.moneda
    , fecha = p.fecha
    , reparto = repartoDePago p
    }

datosDeTransferencia :: Transferencia -> DatosDeTransferencia
datosDeTransferencia t =
  DatosDeTransferencia
    { id = t.id
    , from = participanteId2ULID t.from
    , to = participanteId2ULID t.to
    , monto = t.monto
    , moneda = t.moneda
    }

-- | Las ediciones devuelven 'Nothing' cuando no cambió nada: guardar el mismo
-- formulario dos veces no es algo que pasó.
edicionDeGrupo :: Grupo -> Text -> Moneda -> Maybe EdicionDeGrupo
edicionDeGrupo grupo nombre moneda =
  case (cambio grupo.nombre nombre, cambio grupo.monedaPorDefecto moneda) of
    (Nothing, Nothing) -> Nothing
    (cambioDeNombre, cambioDeMoneda) ->
      Just EdicionDeGrupo{nombre = cambioDeNombre, monedaPorDefecto = cambioDeMoneda}

edicionDeParticipante :: Participante -> Participante -> Maybe EdicionDeParticipante
edicionDeParticipante viejo nuevo =
  if isJust edicion.nombre || edicion.cambiaronDatosDeCobro
    then Just edicion
    else Nothing
  where
    edicion =
      EdicionDeParticipante
        { participante = refParticipante nuevo
        , nombre = cambio viejo.nombre nuevo.nombre
        , cambiaronDatosDeCobro = viejo.datosDeCobro /= nuevo.datosDeCobro
        }

repartoDePago :: Pago -> [RepartoDeParticipante]
repartoDePago pago =
  Map.unionWith juntar (porUlid conPagado resumen.pagado) (porUlid conConsumido resumen.consumido)
    & Map.elems
  where
    resumen = getResumenGasto pago
    conPagado participante monto = RepartoDeParticipante{participante, pagado = monto, consumido = 0}
    conConsumido participante monto = RepartoDeParticipante{participante, pagado = 0, consumido = monto}
    porUlid armar netos =
      comoPorParticipante netos
        & PorParticipante.aPares
        & fmap (\(participante, monto) -> let p = participanteId2ULID participante in (p, armar p monto))
        & Map.fromList
    juntar a b = RepartoDeParticipante{participante = a.participante, pagado = a.pagado + b.pagado, consumido = a.consumido + b.consumido}

edicionDePago :: DatosDePago -> DatosDePago -> Maybe EdicionDePago
edicionDePago viejo nuevo =
  if hayCambios then Just edicion else Nothing
  where
    edicion =
      EdicionDePago
        { pago = RefPago{id = nuevo.id, nombre = nuevo.nombre}
        , nombre = cambio viejo.nombre nuevo.nombre
        , monto = cambio viejo.monto nuevo.monto
        , moneda = cambio viejo.moneda nuevo.moneda
        , fecha = cambio viejo.fecha nuevo.fecha
        , reparto = cambiosDeReparto viejo.reparto nuevo.reparto
        , participantes = sort $ ordNub $ fmap (.participante) (viejo.reparto <> nuevo.reparto)
        }
    hayCambios =
      or
        [ isJust edicion.nombre
        , isJust edicion.monto
        , isJust edicion.moneda
        , isJust edicion.fecha
        , not (null edicion.reparto)
        ]

cambiosDeReparto :: [RepartoDeParticipante] -> [RepartoDeParticipante] -> [CambioDeReparto]
cambiosDeReparto viejo nuevo =
  mapMaybe cambioDeReparto (Map.keys (Map.union porParticipanteViejo porParticipanteNuevo))
  where
    porParticipante = Map.fromList . fmap (\p -> (p.participante, p))
    porParticipanteViejo = porParticipante viejo
    porParticipanteNuevo = porParticipante nuevo

    cambioDeReparto :: ULID -> Maybe CambioDeReparto
    cambioDeReparto participante =
      let nada = RepartoDeParticipante{participante, pagado = 0, consumido = 0}
          antes = Map.findWithDefault nada participante porParticipanteViejo
          despues = Map.findWithDefault nada participante porParticipanteNuevo
          pagado = cambio antes.pagado despues.pagado
          consumido = cambio antes.consumido despues.consumido
      in if isNothing pagado && isNothing consumido
           then Nothing
           else Just CambioDeReparto{participante, pagado, consumido}

-- | 'Nothing' si no cambió nada. Saldarla o desaldarla no es una edición: tiene
-- sus propios eventos.
edicionDeTransferencia :: Transferencia -> Transferencia -> Maybe EdicionDeTransferencia
edicionDeTransferencia vieja nueva =
  if hayCambios then Just edicion else Nothing
  where
    datosViejos = datosDeTransferencia vieja
    datosNuevos = datosDeTransferencia nueva
    edicion =
      EdicionDeTransferencia
        { transferencia = datosNuevos
        , from = cambio datosViejos.from datosNuevos.from
        , to = cambio datosViejos.to datosNuevos.to
        , monto = cambio vieja.monto nueva.monto
        , moneda = cambio vieja.moneda nueva.moneda
        }
    hayCambios =
      or
        [ isJust edicion.from
        , isJust edicion.to
        , isJust edicion.monto
        , isJust edicion.moneda
        ]

-- | Una acción que ya se aplicó, de @antes@ a @despues@: toda acción válida
-- cambia algo, así que siempre hay evento. @nuevoItemId@ es el mismo que se le
-- pasó a 'Repartix.AccionDeRepartija.aplicarAccionDeRepartija'.
--
-- Los items que ya estaban se buscan en @antes@ (el que se reparte o se une
-- desaparece en @despues@); el que la acción crea, y el nombre del unido, en
-- @despues@, donde el nombre ya está limpio.
edicionDeRepartija :: ULID -> Pago -> Pago -> Repartija -> Repartija -> AccionDeRepartija -> EdicionDeRepartija
edicionDeRepartija nuevoItemId pago pagoDespues antes despues accion =
  EdicionDeRepartija
    { pago = refPago pago
    , accion = case accion of
        AgregarUnidades itemId n -> UnidadesAgregadas (deAntes itemId) n
        QuitarUnidades itemId n -> UnidadesQuitadas (deAntes itemId) n
        SepararUnidades itemId n _ -> UnidadesSeparadas (deAntes itemId) n (deDespues nuevoItemId)
        RepartirProporcionalmente itemId -> RepartidoProporcionalmente (deAntes itemId)
        AgregarItem _ monto cantidad -> ItemAgregado (deDespues nuevoItemId) monto cantidad
        UnirItems itemId otroId _ ->
          ItemsUnidos (deAntes itemId) (deAntes otroId) (deDespues itemId).nombre
    , reparto = cambiosDeReparto (repartoDePago pago) (repartoDePago pagoDespues)
    }
  where
    deAntes = buscarEn antes
    deDespues = buscarEn despues

    buscarEn :: Repartija -> ULID -> RefItem
    buscarEn repartija itemId =
      repartija.items
        & find (\i -> i.id == itemId)
        & maybe (RefItem{id = itemId, nombre = "?"}) refItem

Elm.deriveBoth Elm.defaultOptions ''Cambio
Elm.deriveBoth Elm.defaultOptions ''RefParticipante
Elm.deriveBoth Elm.defaultOptions ''RefPago
Elm.deriveBoth Elm.defaultOptions ''RefItem
Elm.deriveBoth Elm.defaultOptions ''Actor
Elm.deriveBoth Elm.defaultOptions ''AltaDeParticipante
Elm.deriveBoth Elm.defaultOptions ''DatosDeGrupo
Elm.deriveBoth Elm.defaultOptions ''EdicionDeGrupo
Elm.deriveBoth Elm.defaultOptions ''EdicionDeParticipante
Elm.deriveBoth Elm.defaultOptions ''ReclamoDeParticipante
Elm.deriveBoth Elm.defaultOptions ''RepartoDeParticipante
Elm.deriveBoth Elm.defaultOptions ''DatosDePago
Elm.deriveBoth Elm.defaultOptions ''CambioDeReparto
Elm.deriveBoth Elm.defaultOptions ''EdicionDePago
Elm.deriveBoth Elm.defaultOptions ''ReclamoDeItem
Elm.deriveBoth Elm.defaultOptions ''ReclamoDeNoConsumio
Elm.deriveBoth Elm.defaultOptions ''AccionEnRepartija
Elm.deriveBoth Elm.defaultOptions ''EdicionDeRepartija
Elm.deriveBoth Elm.defaultOptions ''CambioDeTasas
Elm.deriveBoth Elm.defaultOptions ''DatosDeTransferencia
Elm.deriveBoth Elm.defaultOptions ''EdicionDeTransferencia
Elm.deriveBoth Elm.defaultOptions ''TipoEvento
Elm.deriveBoth Elm.defaultOptions ''EventoGuardado
Elm.deriveBoth Elm.defaultOptions ''PaginaDeEventos
Elm.deriveBoth Elm.defaultOptions ''Novedades
