module Site.Handler.Grupos (
  CreateGrupoParams,
  handleAddMeAsParticipante,
  handleClaimParticipante,
  handleCreateGrupo,
  handleCreateGrupoAsUser,
  handleCreateParticipante,
  handleDeleteParticipante,
  handleFreezeGrupo,
  handleGetMisGrupos,
  handleGetNombresDeGrupos,
  handleGetEventos,
  handleGetNovedades,
  handleMarcarVisto,
  handleGetNetos,
  handleGetRetrospectiva,
  handleGuardarTasasDeCambio,
  handleShowGrupo,
  handleUnclaimParticipante,
  handleUnfreezeGrupo,
  handleUpdateGrupo,
  handleUpdateParticipante,
) where

import Data.Text qualified as Text
import Servant

import Preludat
import Repartix
import Repartix.Evento (Novedades, PaginaDeEventos (..))
import Repartix.Persistence (
  CongelamientoRechazado (..),
  ConteoDeGastos (..),
  GrupoNoEditable (..),
  addParticipante,
  addParticipanteForUser,
  claimParticipante,
  congelarGrupo,
  contarGastos,
  createGrupo,
  createGrupoForUser,
  deleteShallowParticipante,
  editarParticipante,
  existeGrupo,
  fetchDatosDeRetrospectiva,
  fetchEventos,
  fetchGrupo,
  fetchGruposForUser,
  fetchNombresDeGrupos,
  fetchNovedades,
  fetchTransferencias,
  guardarTasasDeCambio,
  marcarEventosVistos,
  netosDeGrupo,
  unclaimParticipante,
  unfreezeGrupo,
  updateGrupo,
  withGrupoDescongelado,
 )
import Repartix.Retrospectiva (Lamina, laminasDeRetrospectiva)
import Site.Api
import Site.Handler.Utils
import Site.Types

handleCreateGrupo :: CreateGrupoParams -> AppHandler Grupo
handleCreateGrupo CreateGrupoParams{grupoName, grupoParticipante} = do
  runBeamWrite $ createGrupo grupoName grupoParticipante

handleCreateGrupoAsUser :: User -> CreateGrupoAsUserParams -> AppHandler Grupo
handleCreateGrupoAsUser user CreateGrupoAsUserParams{grupoName} = do
  runBeamWrite $ createGrupoForUser grupoName user

-- | Todo lo que hace es leer y sumar para mostrar, así que va en
-- 'SoloLectura': la suma de los netos recorre una fila por gasto y
-- participante, que en un grupo grande es justo lo que menos conviene andar
-- marcando con predicate locks.
handleGetNetos :: ULID -> AppHandler ResumenGrupo
handleGetNetos grupoId = do
  grupo <-
    runBeamFastRead (fetchGrupo grupoId)
      `orElseMay` throwJsonError err404 "Grupo no encontrado"

  case grupo.congeladoAt of
    Just _ -> pure ResumenDeGrupoCongelado
    Nothing -> do
      transferencias <- runBeamFastRead $ fetchTransferencias grupoId
      netosDeGastos <- runBeamFastRead $ netosDeGrupo grupoId
      conteo <- runBeamFastRead $ contarGastos grupoId

      let netos = netosDeGastos <> netosDeTransferencias transferencias
      let tabla = tablaDeTasas grupo.monedaPorDefecto grupo.tasasDeCambio

      pure
        $ ResumenDeGrupoAbierto
          ResumenAbierto
            { netos = netos
            , consolidado = consolidarNetos tabla (netosConSaldo netos)
            , cantidadPagos = conteo.total
            , cantidadPagosInvalidos = conteo.invalidos
            }

handleDeleteParticipante :: Maybe User -> Maybe ULID -> ULID -> ULID -> AppHandler DeleteParticipanteResult
handleDeleteParticipante sesion declarado grupoId participanteId = do
  result <- runBeamWrite $ deleteShallowParticipante (actorDe sesion declarado) grupoId participanteId
  pure $ case result of
    Left rejection -> DeleteRejected rejection
    Right () -> DeleteAccepted participanteId

handleShowGrupo :: ULID -> AppHandler Grupo
handleShowGrupo grupoId = do
  runBeamFastRead (fetchGrupo grupoId)
    `orElseMay` throwJsonError err404 "Grupo no encontrado"

handleCreateParticipante :: Maybe User -> Maybe ULID -> ULID -> ParticipanteAddParams -> AppHandler Participante
handleCreateParticipante sesion declarado grupoId ParticipanteAddParams{name} = do
  runBeamWrite (addParticipante (actorDe sesion declarado) grupoId name)
    `Site.Handler.Utils.orElse` throwParticipanteError

handleUpdateParticipante :: Maybe User -> Maybe ULID -> ULID -> ULID -> ParticipanteUpdateParams -> AppHandler Participante
handleUpdateParticipante sesion declarado grupoId participanteId params = do
  -- Vacío es lo mismo que no haberlo cargado.
  let datosDeCobro = mfilter (not . Text.null) (Text.strip <$> params.datosDeCobro)

  runBeamWrite (editarParticipante (actorDe sesion declarado) grupoId participanteId params.nombre datosDeCobro)
    `Site.Handler.Utils.orElse` throwParticipanteError

-- | Crear y editar responden con un error HTTP; reclamar y borrar, en cambio,
-- los devuelven dentro del resultado.
throwParticipanteError :: ParticipanteError -> AppHandler a
throwParticipanteError = \case
  ParticipanteNotFound -> throwJsonError err404 "Participante no encontrado"
  EmptyName -> throwJsonError err400 "El nombre no puede estar vacío"
  NameAlreadyTaken -> throwJsonError err409 "Ya hay un participante con ese nombre"
  ParticipanteInUse _ -> throwJsonError err409 "Este participante está siendo usado"

handleGetMisGrupos :: User -> AppHandler [GrupoParaUsuario]
handleGetMisGrupos user = do
  runBeamFastRead $ fetchGruposForUser user.id

handleGetNombresDeGrupos :: [ULID] -> AppHandler [GrupoConNombre]
handleGetNombresDeGrupos grupoIds = do
  let pedidos = ordNub grupoIds
  when (length pedidos > maximoDeGruposPorPedido)
    $ throwJsonError err400
    $ "No se pueden pedir más de "
    <> show maximoDeGruposPorPedido
    <> " grupos a la vez"
  grupos <- runBeamFastRead $ fetchNombresDeGrupos pedidos
  pure $ grupos & fmap (\(grupoId, nombre) -> GrupoConNombre{id = grupoId, nombre = nombre})

maximoDeGruposPorPedido :: Int
maximoDeGruposPorPedido = 100

handleClaimParticipante :: User -> ULID -> ULID -> AppHandler ClaimParticipanteResult
handleClaimParticipante user grupoId participanteId = do
  result <- runBeamWrite $ claimParticipante grupoId participanteId user.id
  pure $ case result of
    Left rejection -> ClaimRejected rejection
    Right participante -> ClaimAccepted participante

handleAddMeAsParticipante :: User -> ULID -> ParticipanteAddParams -> AppHandler ClaimParticipanteResult
handleAddMeAsParticipante user grupoId ParticipanteAddParams{name} = do
  result <- runBeamWrite $ addParticipanteForUser grupoId name user.id
  pure $ case result of
    Left rejection -> ClaimRejected rejection
    Right participante -> ClaimAccepted participante

handleUnclaimParticipante :: User -> ULID -> ULID -> AppHandler Participante
handleUnclaimParticipante user grupoId participanteId = do
  runBeamWrite $ unclaimParticipante grupoId participanteId user.id

handleFreezeGrupo :: Maybe User -> Maybe ULID -> ULID -> AppHandler Grupo
handleFreezeGrupo sesion declarado grupoId = do
  resultado <- runBeamWrite $ congelarGrupo (actorDe sesion declarado) grupoId

  case resultado of
    Right grupo -> pure grupo
    Left GrupoNoExiste -> throwJsonError err404 "Grupo no encontrado"
    Left (HayGastosInvalidos cantidad) ->
      throwJsonError err409
        $ if cantidad == 1
          then "Hay 1 gasto inválido, arreglalo antes de congelar el grupo"
          else "Hay " <> show cantidad <> " gastos inválidos, arreglalos antes de congelar el grupo"
    -- El error dice qué monedas faltan porque el front puede mandar a cargarlas.
    Left (FaltanTasasDeCambio monedas) ->
      throwJsonError err409
        $ "Faltan las tasas de cambio de: "
        <> Text.intercalate ", " (fmap show monedas)

handleUnfreezeGrupo :: Maybe User -> Maybe ULID -> ULID -> AppHandler Grupo
handleUnfreezeGrupo sesion declarado grupoId = do
  runBeamWrite
    ( do
        unfreezeGrupo (actorDe sesion declarado) grupoId
        fetchGrupo grupoId
    )
    `orElseMay` throwJsonError err404 "Grupo no encontrado"

handleUpdateGrupo :: Maybe User -> Maybe ULID -> ULID -> UpdateGrupoParams -> AppHandler Grupo
handleUpdateGrupo sesion declarado grupoId params = do
  runBeamWrite
    ( fetchGrupo grupoId >>= \case
        Nothing -> pure $ Left GrupoInexistente
        -- Las transferencias congeladas están en la moneda por defecto de
        -- cuando se congeló: cambiarla ahora las dejaría hablando de otra
        -- moneda. El nombre sí se puede cambiar.
        Just grupo
          | estaCongelado grupo && params.monedaPorDefecto /= grupo.monedaPorDefecto ->
              pure $ Left GrupoYaCongelado
          | otherwise -> do
              updateGrupo (actorDe sesion declarado) grupo params.nombre params.monedaPorDefecto
              maybeToRight GrupoInexistente <$> fetchGrupo grupoId
    )
    `orElse` throwGrupoNoEditable

handleGuardarTasasDeCambio :: Maybe User -> Maybe ULID -> ULID -> Moneda -> [TasaDeCambio] -> AppHandler [TasaDeCambio]
handleGuardarTasasDeCambio sesion declarado grupoId moneda tasas = do
  -- La tabla usa una tasa por moneda y descarta la que no le sirve a 'moneda':
  -- la ajena, la de una moneda consigo misma, la que tiene un lado en cero y la
  -- repetida. Si sobró alguna es que algo de eso pasó; cuál no lo decimos
  -- porque el front no llega a ver el cuerpo del 400.
  unless (cantidadDeTasas (tablaDeTasas moneda tasas) == length tasas)
    $ throwJsonError err400 "Alguna de las tasas de cambio no es válida"

  -- La tasa es lo que fija las deudas al congelar, así que cambiarla después
  -- dejaría las transferencias guardadas hablando de otro tipo de cambio.
  runBeamWrite (withGrupoDescongelado grupoId $ guardarTasasDeCambio (actorDe sesion declarado) grupoId moneda tasas)
    `orElse` throwGrupoNoEditable

handleGetEventos :: ULID -> Maybe ULID -> AppHandler PaginaDeEventos
handleGetEventos grupoId antesDe =
  runBeamFastRead
    ( do
        pagina <- fetchEventos grupoId antesDe
        if null pagina.eventos
          then (pagina <$) . guard <$> existeGrupo grupoId
          else pure (Just pagina)
    )
    `orElseMay` throwJsonError err404 "Grupo no encontrado"

handleGetNovedades :: ULID -> ULID -> AppHandler Novedades
handleGetNovedades grupoId participanteId =
  runBeamFastRead (fetchNovedades grupoId participanteId)
    `orElseMay` throwJsonError err404 "Participante no encontrado"

handleMarcarVisto :: ULID -> ULID -> ULID -> AppHandler Novedades
handleMarcarVisto grupoId participanteId eventoId =
  runBeamWrite
    ( do
        marcarEventosVistos grupoId participanteId eventoId
        fetchNovedades grupoId participanteId
    )
    `orElseMay` throwJsonError err404 "Participante no encontrado"

handleGetRetrospectiva :: ULID -> AppHandler [Lamina]
handleGetRetrospectiva grupoId = do
  datos <-
    runBeamFastRead (fetchDatosDeRetrospectiva grupoId)
      `orElseMay` throwJsonError err404 "Grupo no encontrado"
  pure $ laminasDeRetrospectiva datos
