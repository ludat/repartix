{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE NoFieldSelectors #-}

-- | Lo que le pasó a un grupo, para mostrarlo en su historial.
--
-- Cada evento lleva una foto de lo necesario para mostrarlo (nombres, montos),
-- porque lo que describe puede no existir más: el evento de un pago borrado
-- tiene que poder decir qué pago era sin ir a buscarlo a @pagos@.
--
-- El JSON de los datos de cada evento es lo que se guarda en
-- @eventos_grupo.payload@ (ver "Repartix.Persistence.FormatoDeEvento"), y los
-- eventos guardados no se tocan nunca. Por eso estos tipos no usan tipos del
-- dominio (cambiar 'Parte' o 'Monto' no puede cambiar lo guardado) y cada monto
-- lleva su moneda. Agregar campos 'Maybe' es seguro; para cambiar otra cosa hace
-- falta un tipo de evento nuevo que conviva con el viejo. @test/golden/eventos@
-- tiene payloads de cada tipo que se tienen que seguir pudiendo leer.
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
  FormaDeRepartir (..),
  PagoAnterior (..),
  ParteDeEvento (..),
  TasaDeEvento (..),
  UnidadesMinimas (..),
  Dinero (..),
  dinero,
  parteDeEvento,
  cambioDeTasas,
  EdicionDeParticipante (..),
  EdicionDeRepartija (..),
  EdicionDeTransferencia (..),
  EventoGuardado (..),
  LecturaDeEvento (..),
  EventoIlegible (..),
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
  formaDeRepartir,
  formaPorPartes,
  pagoAnterior,
  edicionDeParticipante,
  edicionDeRepartija,
  edicionDeTransferencia,
  interesados,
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
import Repartix.Deudas (Distribucion (..), DistribucionPartes (..), Parte (..), TipoDistribucion (..), Transferencia (..))
import Repartix.Moneda (Moneda, escalaDe)
import Repartix.Monto (Monto, mantisaEn)
import Repartix.Netos (comoPorParticipante)
import Repartix.Participante (Participante (..), ParticipanteId, participanteId2ULID)
import Repartix.PorParticipante qualified as PorParticipante
import Repartix.Repartija (Repartija (..), RepartijaClaim (..), RepartijaItem (..))
import Repartix.TasaDeCambio (TasaDeCambio (..))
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
  , evento :: LecturaDeEvento
  , ocurridoAt :: UTCTime
  }
  deriving (Show, Eq, Generic)

data LecturaDeEvento
  = Legible TipoEvento
  | Ilegible EventoIlegible
  deriving (Show, Eq, Generic)

data EventoIlegible = EventoIlegible
  { tipo :: Text
  , contenido :: Text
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

newtype UnidadesMinimas = UnidadesMinimas Integer
  deriving stock (Generic)
  deriving newtype (Show, Eq, Ord, Num)

data Dinero = Dinero
  { moneda :: Moneda
  , unidades :: UnidadesMinimas
  }
  deriving (Show, Eq, Generic)

data ParteDeEvento = ParteDeEvento
  { participante :: ULID
  , montoFijo :: Maybe Dinero
  , cuota :: Maybe Int
  }
  deriving (Show, Eq, Generic)

data TasaDeEvento = TasaDeEvento
  { una :: Dinero
  , otra :: Dinero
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
  , pagado :: Dinero
  , consumido :: Dinero
  }
  deriving (Show, Eq, Generic)

data DatosDePago = DatosDePago
  { id :: ULID
  , nombre :: Text
  , monto :: Dinero
  , fecha :: Day
  , reparto :: [RepartoDeParticipante]
  }
  deriving (Show, Eq, Generic)

data EdicionDePago = EdicionDePago
  { pago :: RefPago
  , nombre :: Maybe (Cambio Text)
  , monto :: Maybe (Cambio Dinero)
  , fecha :: Maybe (Cambio Day)
  , pagadores :: Maybe (Cambio FormaDeRepartir)
  , deudores :: Maybe (Cambio FormaDeRepartir)
  , reparto :: [CambioDeReparto]
  , participantes :: [ULID]
  }
  deriving (Show, Eq, Generic)

data FormaDeRepartir
  = RepartoPorPartes [ParteDeEvento]
  | RepartoPorRepartija
  deriving (Show, Eq, Generic)

data PagoAnterior = PagoAnterior
  { datos :: DatosDePago
  , pagadores :: Maybe FormaDeRepartir
  , deudores :: Maybe FormaDeRepartir
  }
  deriving (Show, Eq, Generic)

data CambioDeReparto = CambioDeReparto
  { participante :: ULID
  , pagado :: Maybe (Cambio Dinero)
  , consumido :: Maybe (Cambio Dinero)
  }
  deriving (Show, Eq, Generic)

data ReclamoDeItem = ReclamoDeItem
  { pago :: RefPago
  , repartija :: ULID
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
  , repartija :: ULID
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
    ItemAgregado RefItem Dinero Int
  | -- | El item que queda (con el nombre de antes), el que desaparece y el
    -- nombre que queda.
    ItemsUnidos RefItem RefItem Text
  deriving (Show, Eq, Generic)

data CambioDeTasas = CambioDeTasas
  { moneda :: Moneda
  , tasas :: [TasaDeEvento]
  }
  deriving (Show, Eq, Generic)

data DatosDeTransferencia = DatosDeTransferencia
  { id :: ULID
  , from :: ULID
  , to :: ULID
  , monto :: Dinero
  }
  deriving (Show, Eq, Generic)

-- | La transferencia como quedó, más lo que cambió.
data EdicionDeTransferencia = EdicionDeTransferencia
  { transferencia :: DatosDeTransferencia
  , from :: Maybe (Cambio ULID)
  , to :: Maybe (Cambio ULID)
  , monto :: Maybe (Cambio Dinero)
  }
  deriving (Show, Eq, Generic)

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
    | isJust e.nombre || isJust e.monto || isJust e.fecha -> algunos e.participantes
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
    , repartija = repartija.id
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
    , monto = dinero p.moneda p.monto
    , fecha = p.fecha
    , reparto = repartoDePago p
    }

datosDeTransferencia :: Transferencia -> DatosDeTransferencia
datosDeTransferencia t =
  DatosDeTransferencia
    { id = t.id
    , from = participanteId2ULID t.from
    , to = participanteId2ULID t.to
    , monto = dinero t.moneda t.monto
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
  Map.unionWith sumar (porUlid (\monto -> (monto, 0)) resumen.pagado) (porUlid (\monto -> (0, monto)) resumen.consumido)
    & Map.toList
    & fmap (\(participante, (pagado, consumido)) -> RepartoDeParticipante{participante, pagado = dinero pago.moneda pagado, consumido = dinero pago.moneda consumido})
  where
    resumen = getResumenGasto pago
    porUlid armar netos =
      comoPorParticipante netos
        & PorParticipante.aPares
        & fmap (\(participante, monto) -> (participanteId2ULID participante, armar monto))
        & Map.fromList
    sumar (pagadoA, consumidoA) (pagadoB, consumidoB) = (pagadoA + pagadoB, consumidoA + consumidoB)

dinero :: Moneda -> Monto -> Dinero
dinero moneda monto = Dinero{moneda, unidades = UnidadesMinimas (mantisaEn (escalaDe moneda) monto)}

parteDeEvento :: Moneda -> Parte -> ParteDeEvento
parteDeEvento moneda = \case
  MontoFijo monto p -> ParteDeEvento{participante = participanteId2ULID p, montoFijo = Just (dinero moneda monto), cuota = Nothing}
  Ponderado n p -> ParteDeEvento{participante = participanteId2ULID p, montoFijo = Nothing, cuota = Just (fromIntegral n)}
  PonderadoYMontoFijo monto n p -> ParteDeEvento{participante = participanteId2ULID p, montoFijo = Just (dinero moneda monto), cuota = Just (fromIntegral n)}

tasaDeEvento :: TasaDeCambio -> TasaDeEvento
tasaDeEvento t =
  TasaDeEvento
    { una = dinero t.unaMoneda t.unMonto
    , otra = dinero t.otraMoneda t.otroMonto
    }

cambioDeTasas :: Moneda -> [TasaDeCambio] -> CambioDeTasas
cambioDeTasas moneda tasas = CambioDeTasas{moneda, tasas = fmap tasaDeEvento tasas}

formaPorPartes :: [ParteDeEvento] -> FormaDeRepartir
formaPorPartes = RepartoPorPartes . sortOn (.participante)

formaDeRepartir :: Moneda -> Distribucion -> FormaDeRepartir
formaDeRepartir moneda distribucion = case distribucion.tipo of
  TipoDistribucionPartes partes -> formaPorPartes (fmap (parteDeEvento moneda) partes.partes)
  TipoDistribucionRepartija _ -> RepartoPorRepartija

pagoAnterior :: Pago -> PagoAnterior
pagoAnterior p =
  PagoAnterior
    { datos = datosDePago p
    , pagadores = Just (formaDeRepartir p.moneda p.pagadores)
    , deudores = Just (formaDeRepartir p.moneda p.deudores)
    }

edicionDePago :: PagoAnterior -> Pago -> Maybe EdicionDePago
edicionDePago anterior pagoNuevo =
  if hayCambios then Just edicion else Nothing
  where
    viejo = anterior.datos
    nuevo = datosDePago pagoNuevo
    cambioDeForma antes despues = antes >>= \a -> cambio a (formaDeRepartir pagoNuevo.moneda despues)
    edicion =
      EdicionDePago
        { pago = RefPago{id = nuevo.id, nombre = nuevo.nombre}
        , nombre = cambio viejo.nombre nuevo.nombre
        , monto = cambio viejo.monto nuevo.monto
        , fecha = cambio viejo.fecha nuevo.fecha
        , pagadores = cambioDeForma anterior.pagadores pagoNuevo.pagadores
        , deudores = cambioDeForma anterior.deudores pagoNuevo.deudores
        , reparto = cambiosDeReparto viejo.monto.moneda viejo.reparto nuevo.monto.moneda nuevo.reparto
        , participantes = sort $ ordNub $ fmap (.participante) (viejo.reparto <> nuevo.reparto)
        }
    hayCambios =
      or
        [ isJust edicion.nombre
        , isJust edicion.monto
        , isJust edicion.fecha
        , not (null edicion.reparto)
        ]

cambiosDeReparto :: Moneda -> [RepartoDeParticipante] -> Moneda -> [RepartoDeParticipante] -> [CambioDeReparto]
cambiosDeReparto monedaVieja viejo monedaNueva nuevo =
  mapMaybe cambioDeReparto (Map.keys (Map.union porParticipanteViejo porParticipanteNuevo))
  where
    porParticipante = Map.fromList . fmap (\p -> (p.participante, p))
    porParticipanteViejo = porParticipante viejo
    porParticipanteNuevo = porParticipante nuevo

    cambioDeReparto :: ULID -> Maybe CambioDeReparto
    cambioDeReparto participante =
      let nada moneda = RepartoDeParticipante{participante, pagado = Dinero{moneda, unidades = 0}, consumido = Dinero{moneda, unidades = 0}}
          antes = Map.findWithDefault (nada monedaVieja) participante porParticipanteViejo
          despues = Map.findWithDefault (nada monedaNueva) participante porParticipanteNuevo
          pagado = cambioDeDinero antes.pagado despues.pagado
          consumido = cambioDeDinero antes.consumido despues.consumido
      in if isNothing pagado && isNothing consumido
           then Nothing
           else Just CambioDeReparto{participante, pagado, consumido}

    cambioDeDinero :: Dinero -> Dinero -> Maybe (Cambio Dinero)
    cambioDeDinero antes despues
      | antes.unidades == 0 && despues.unidades == 0 = Nothing
      | otherwise = cambio antes despues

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
        , monto = cambio datosViejos.monto datosNuevos.monto
        }
    hayCambios =
      or
        [ isJust edicion.from
        , isJust edicion.to
        , isJust edicion.monto
        ]

-- | Una acción que ya se aplicó, de @antes@ a @despues@: toda acción válida
-- cambia algo, así que siempre hay evento. @nuevoItemId@ es el mismo que se le
-- pasó a 'Repartix.AccionDeRepartija.aplicarAccionDeRepartija'.
--
-- Los items que ya estaban se buscan en @antes@ (el que se reparte o se une
-- desaparece en @despues@); el que la acción crea, y el nombre del unido, en
-- @despues@, donde el nombre ya está limpio.
edicionDeRepartija :: ULID -> Pago -> [CambioDeReparto] -> Repartija -> Repartija -> AccionDeRepartija -> EdicionDeRepartija
edicionDeRepartija nuevoItemId pago reparto antes despues accion =
  EdicionDeRepartija
    { pago = refPago pago
    , repartija = antes.id
    , accion = case accion of
        AgregarUnidades itemId n -> UnidadesAgregadas (deAntes itemId) n
        QuitarUnidades itemId n -> UnidadesQuitadas (deAntes itemId) n
        SepararUnidades itemId n _ -> UnidadesSeparadas (deAntes itemId) n (deDespues nuevoItemId)
        RepartirProporcionalmente itemId -> RepartidoProporcionalmente (deAntes itemId)
        AgregarItem _ monto cantidad -> ItemAgregado (deDespues nuevoItemId) (dinero pago.moneda monto) cantidad
        UnirItems itemId otroId _ ->
          ItemsUnidos (deAntes itemId) (deAntes otroId) (deDespues itemId).nombre
    , reparto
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
Elm.deriveBoth Elm.defaultOptions ''UnidadesMinimas
Elm.deriveBoth Elm.defaultOptions ''Dinero
Elm.deriveBoth Elm.defaultOptions ''ParteDeEvento
Elm.deriveBoth Elm.defaultOptions ''TasaDeEvento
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
Elm.deriveBoth Elm.defaultOptions ''FormaDeRepartir
Elm.deriveBoth Elm.defaultOptions ''EdicionDePago
Elm.deriveBoth Elm.defaultOptions ''ReclamoDeItem
Elm.deriveBoth Elm.defaultOptions ''ReclamoDeNoConsumio
Elm.deriveBoth Elm.defaultOptions ''AccionEnRepartija
Elm.deriveBoth Elm.defaultOptions ''EdicionDeRepartija
Elm.deriveBoth Elm.defaultOptions ''CambioDeTasas
Elm.deriveBoth Elm.defaultOptions ''DatosDeTransferencia
Elm.deriveBoth Elm.defaultOptions ''EdicionDeTransferencia
Elm.deriveBoth Elm.defaultOptions ''TipoEvento
Elm.deriveBoth Elm.defaultOptions ''EventoIlegible
Elm.deriveBoth Elm.defaultOptions ''LecturaDeEvento
Elm.deriveBoth Elm.defaultOptions ''EventoGuardado
Elm.deriveBoth Elm.defaultOptions ''PaginaDeEventos
Elm.deriveBoth Elm.defaultOptions ''Novedades
