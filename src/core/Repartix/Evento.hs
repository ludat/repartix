{-# LANGUAGE StrictData #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE NoFieldSelectors #-}

module Repartix.Evento (
  AccionEnRepartija (..),
  Actor (..),
  Cambio (..),
  CambioDeTasas (..),
  DatosDeGrupo (..),
  DatosDePago (..),
  DatosDeTransferencia (..),
  EdicionDeGrupo (..),
  CambioDePagadoYConsumido (..),
  EdicionDePago (..),
  DistribucionDeEvento (..),
  PagoAnterior (..),
  TasaDeEvento (..),
  cambioDeTasas,
  EdicionDeParticipante (..),
  EdicionDeRepartija (..),
  EdicionDeTransferencia (..),
  Evento (..),
  LecturaDeEvento (..),
  EventoIlegible (..),
  Novedades (..),
  PagadoYConsumidoDeParticipante (..),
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
  cambiosDePagadoYConsumido,
  datosDePago,
  datosDeTransferencia,
  edicionDeGrupo,
  edicionDePago,
  distribucionDeEvento,
  distribucionPorPartes,
  edicionDeParticipante,
  edicionDeRepartija,
  edicionDeTransferencia,
  pagadoYConsumidoDePago,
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
import Repartix.Monto (Monto, mantisaEn, mkMonto)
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

data Evento = Evento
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
  { eventos :: [Evento]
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

data TasaDeEvento = TasaDeEvento
  { unaMoneda :: Moneda
  , otraMoneda :: Moneda
  , unMonto :: Monto
  , otroMonto :: Monto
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
  , moneda :: Moneda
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

data PagadoYConsumidoDeParticipante = PagadoYConsumidoDeParticipante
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
  , pagadoYConsumido :: [PagadoYConsumidoDeParticipante]
  }
  deriving (Show, Eq, Generic)

data EdicionDePago = EdicionDePago
  { pago :: RefPago
  , nombre :: Maybe (Cambio Text)
  , monto :: Maybe (Cambio Monto)
  , moneda :: Maybe (Cambio Moneda)
  , fecha :: Maybe (Cambio Day)
  , pagadores :: Maybe (Cambio DistribucionDeEvento)
  , deudores :: Maybe (Cambio DistribucionDeEvento)
  , pagadoYConsumido :: [CambioDePagadoYConsumido]
  , participantes :: [ULID]
  }
  deriving (Show, Eq, Generic)

data DistribucionDeEvento
  = DistribucionPorPartes [Parte]
  | DistribucionPorRepartija
  deriving (Show, Eq, Generic)

data PagoAnterior = PagoAnterior
  { datos :: DatosDePago
  , pagadores :: Maybe DistribucionDeEvento
  , deudores :: Maybe DistribucionDeEvento
  }
  deriving (Show, Eq, Generic)

data CambioDePagadoYConsumido = CambioDePagadoYConsumido
  { participante :: ULID
  , pagado :: Maybe (Cambio Monto)
  , consumido :: Maybe (Cambio Monto)
  }
  deriving (Show, Eq, Generic)

data ReclamoDeItem = ReclamoDeItem
  { pago :: RefPago
  , repartija :: ULID
  , item :: RefItem
  , participante :: ULID
  , cantidad :: Maybe Int
  , pagadoYConsumido :: [CambioDePagadoYConsumido]
  }
  deriving (Show, Eq, Generic)

data ReclamoDeNoConsumio = ReclamoDeNoConsumio
  { pago :: RefPago
  , repartija :: ULID
  , participante :: ULID
  , pagadoYConsumido :: [CambioDePagadoYConsumido]
  }
  deriving (Show, Eq, Generic)

data EdicionDeRepartija = EdicionDeRepartija
  { pago :: RefPago
  , repartija :: ULID
  , accion :: AccionEnRepartija
  , pagadoYConsumido :: [CambioDePagadoYConsumido]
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
  , tasas :: [TasaDeEvento]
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
refPago p = RefPago{id = p.pagoId, nombre = p.nombre, moneda = p.moneda}

refItem :: RepartijaItem -> RefItem
refItem i = RefItem{id = i.id, nombre = i.nombre}

actorReclamado :: ULID -> Participante -> Actor
actorReclamado userId participante =
  Actor{userId = Just userId, participante = Just participante.id}

reclamoDeParticipante :: ULID -> Participante -> ReclamoDeParticipante
reclamoDeParticipante userId participante =
  ReclamoDeParticipante{participante = refParticipante participante, userId}

reclamoDeItem :: Pago -> Repartija -> [CambioDePagadoYConsumido] -> RepartijaClaim -> ReclamoDeItem
reclamoDeItem pago repartija pagadoYConsumido claim =
  ReclamoDeItem
    { pago = refPago pago
    , repartija = repartija.id
    , item =
        repartija.items
          & find (\item -> item.id == claim.itemId)
          & maybe RefItem{id = claim.itemId, nombre = "?"} refItem
    , participante = participanteId2ULID claim.participante
    , cantidad = claim.cantidad
    , pagadoYConsumido
    }

reclamoDeNoConsumio :: Pago -> Repartija -> [CambioDePagadoYConsumido] -> ParticipanteId -> ReclamoDeNoConsumio
reclamoDeNoConsumio pago repartija pagadoYConsumido participanteId =
  ReclamoDeNoConsumio
    { pago = refPago pago
    , repartija = repartija.id
    , participante = participanteId2ULID participanteId
    , pagadoYConsumido
    }

datosDePago :: Pago -> DatosDePago
datosDePago p =
  DatosDePago
    { id = p.pagoId
    , nombre = p.nombre
    , monto = enMoneda p.moneda p.monto
    , moneda = p.moneda
    , fecha = p.fecha
    , pagadoYConsumido = pagadoYConsumidoDePago p
    }

datosDeTransferencia :: Transferencia -> DatosDeTransferencia
datosDeTransferencia t =
  DatosDeTransferencia
    { id = t.id
    , from = participanteId2ULID t.from
    , to = participanteId2ULID t.to
    , monto = enMoneda t.moneda t.monto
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

pagadoYConsumidoDePago :: Pago -> [PagadoYConsumidoDeParticipante]
pagadoYConsumidoDePago pago =
  Map.unionWith sumar (porUlid (\monto -> (monto, 0)) resumen.pagado) (porUlid (\monto -> (0, monto)) resumen.consumido)
    & Map.toList
    & fmap (\(participante, (pagado, consumido)) -> PagadoYConsumidoDeParticipante{participante, pagado = enMoneda pago.moneda pagado, consumido = enMoneda pago.moneda consumido})
  where
    resumen = getResumenGasto pago
    porUlid armar netos =
      comoPorParticipante netos
        & PorParticipante.aPares
        & fmap (\(participante, monto) -> (participanteId2ULID participante, armar monto))
        & Map.fromList
    sumar (pagadoA, consumidoA) (pagadoB, consumidoB) = (pagadoA + pagadoB, consumidoA + consumidoB)

enMoneda :: Moneda -> Monto -> Monto
enMoneda moneda monto = mkMonto escala (mantisaEn escala monto)
  where
    escala = escalaDe moneda

tasaDeEvento :: TasaDeCambio -> TasaDeEvento
tasaDeEvento t =
  TasaDeEvento
    { unaMoneda = t.unaMoneda
    , otraMoneda = t.otraMoneda
    , unMonto = enMoneda t.unaMoneda t.unMonto
    , otroMonto = enMoneda t.otraMoneda t.otroMonto
    }

cambioDeTasas :: Moneda -> [TasaDeCambio] -> CambioDeTasas
cambioDeTasas moneda tasas = CambioDeTasas{moneda, tasas = fmap tasaDeEvento tasas}

distribucionPorPartes :: [Parte] -> DistribucionDeEvento
distribucionPorPartes = DistribucionPorPartes . sortOn (participanteId2ULID . participanteDeParte)

participanteDeParte :: Parte -> ParticipanteId
participanteDeParte = \case
  MontoFijo _ p -> p
  Ponderado _ p -> p
  PonderadoYMontoFijo _ _ p -> p

distribucionDeEvento :: Distribucion -> DistribucionDeEvento
distribucionDeEvento distribucion = case distribucion.tipo of
  TipoDistribucionPartes partes -> distribucionPorPartes partes.partes
  TipoDistribucionRepartija _ -> DistribucionPorRepartija

edicionDePago :: PagoAnterior -> Pago -> Maybe EdicionDePago
edicionDePago anterior pagoNuevo =
  if hayCambios then Just edicion else Nothing
  where
    viejo = anterior.datos
    nuevo = datosDePago pagoNuevo
    cambioDeMoneda = cambio viejo.moneda nuevo.moneda
    cambioDeDistribucion antes despues = antes >>= \a -> cambio a (distribucionDeEvento despues)
    edicion =
      EdicionDePago
        { pago = refPago pagoNuevo
        , nombre = cambio viejo.nombre nuevo.nombre
        , monto = cambioDeMonto (isJust cambioDeMoneda) viejo.monto nuevo.monto
        , moneda = cambioDeMoneda
        , fecha = cambio viejo.fecha nuevo.fecha
        , pagadores = cambioDeDistribucion anterior.pagadores pagoNuevo.pagadores
        , deudores = cambioDeDistribucion anterior.deudores pagoNuevo.deudores
        , pagadoYConsumido = cambiosDePagadoYConsumido (isJust cambioDeMoneda) viejo.pagadoYConsumido nuevo.pagadoYConsumido
        , participantes = sort $ ordNub $ fmap (.participante) (viejo.pagadoYConsumido <> nuevo.pagadoYConsumido)
        }
    hayCambios =
      or
        [ isJust edicion.nombre
        , isJust edicion.monto
        , isJust edicion.fecha
        , not (null edicion.pagadoYConsumido)
        ]

cambioDeMonto :: Bool -> Monto -> Monto -> Maybe (Cambio Monto)
cambioDeMonto cambioLaMoneda antes despues
  | cambioLaMoneda = Just Cambio{antes, despues}
  | otherwise = cambio antes despues

cambiosDePagadoYConsumido :: Bool -> [PagadoYConsumidoDeParticipante] -> [PagadoYConsumidoDeParticipante] -> [CambioDePagadoYConsumido]
cambiosDePagadoYConsumido cambioLaMoneda viejo nuevo =
  mapMaybe cambioDePagadoYConsumido (Map.keys (Map.union porParticipanteViejo porParticipanteNuevo))
  where
    porParticipante = Map.fromList . fmap (\p -> (p.participante, p))
    porParticipanteViejo = porParticipante viejo
    porParticipanteNuevo = porParticipante nuevo

    cambioDePagadoYConsumido :: ULID -> Maybe CambioDePagadoYConsumido
    cambioDePagadoYConsumido participante =
      let nada = PagadoYConsumidoDeParticipante{participante, pagado = 0, consumido = 0}
          antes = Map.findWithDefault nada participante porParticipanteViejo
          despues = Map.findWithDefault nada participante porParticipanteNuevo
          pagado = cambioSiNoEsCero antes.pagado despues.pagado
          consumido = cambioSiNoEsCero antes.consumido despues.consumido
      in if isNothing pagado && isNothing consumido
           then Nothing
           else Just CambioDePagadoYConsumido{participante, pagado, consumido}

    cambioSiNoEsCero :: Monto -> Monto -> Maybe (Cambio Monto)
    cambioSiNoEsCero antes despues
      | antes == 0 && despues == 0 = Nothing
      | otherwise = cambioDeMonto cambioLaMoneda antes despues

-- | 'Nothing' si no cambió nada. Saldarla o desaldarla no es una edición: tiene
-- sus propios eventos.
edicionDeTransferencia :: Transferencia -> Transferencia -> Maybe EdicionDeTransferencia
edicionDeTransferencia vieja nueva =
  if hayCambios then Just edicion else Nothing
  where
    datosViejos = datosDeTransferencia vieja
    datosNuevos = datosDeTransferencia nueva
    cambioDeMoneda = cambio datosViejos.moneda datosNuevos.moneda
    edicion =
      EdicionDeTransferencia
        { transferencia = datosNuevos
        , from = cambio datosViejos.from datosNuevos.from
        , to = cambio datosViejos.to datosNuevos.to
        , monto = cambioDeMonto (isJust cambioDeMoneda) datosViejos.monto datosNuevos.monto
        , moneda = cambioDeMoneda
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
edicionDeRepartija :: ULID -> Pago -> [CambioDePagadoYConsumido] -> Repartija -> Repartija -> AccionDeRepartija -> EdicionDeRepartija
edicionDeRepartija nuevoItemId pago pagadoYConsumido antes despues accion =
  EdicionDeRepartija
    { pago = refPago pago
    , repartija = antes.id
    , accion = case accion of
        AgregarUnidades itemId n -> UnidadesAgregadas (deAntes itemId) n
        QuitarUnidades itemId n -> UnidadesQuitadas (deAntes itemId) n
        SepararUnidades itemId n _ -> UnidadesSeparadas (deAntes itemId) n (deDespues nuevoItemId)
        RepartirProporcionalmente itemId -> RepartidoProporcionalmente (deAntes itemId)
        AgregarItem _ monto cantidad -> ItemAgregado (deDespues nuevoItemId) (enMoneda pago.moneda monto) cantidad
        UnirItems itemId otroId _ ->
          ItemsUnidos (deAntes itemId) (deAntes otroId) (deDespues itemId).nombre
    , pagadoYConsumido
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
Elm.deriveBoth Elm.defaultOptions ''PagadoYConsumidoDeParticipante
Elm.deriveBoth Elm.defaultOptions ''DatosDePago
Elm.deriveBoth Elm.defaultOptions ''CambioDePagadoYConsumido
Elm.deriveBoth Elm.defaultOptions ''DistribucionDeEvento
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
Elm.deriveBoth Elm.defaultOptions ''Evento
Elm.deriveBoth Elm.defaultOptions ''PaginaDeEventos
Elm.deriveBoth Elm.defaultOptions ''Novedades
