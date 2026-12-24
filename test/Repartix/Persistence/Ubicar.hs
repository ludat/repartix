module Repartix.Persistence.Ubicar (
  enRepartija,
  enRepartijaDelClaim,
  saveRepartijaClaimValido,
) where

import Protolude

import Repartix (RepartijaClaim, RepartijaForFrontend)
import Repartix.Evento (Actor)
import Repartix.Persistence (UbicacionDeRepartija, fetchUbicacionDeClaim, fetchUbicacionDeRepartija, saveRepartijaClaim)
import Repartix.Persistence.Pg (Pg)
import Repartix.ULID (ULID)

enRepartija :: ULID -> (UbicacionDeRepartija -> Pg a) -> Pg a
enRepartija repartijaId accion =
  fetchUbicacionDeRepartija repartijaId >>= maybe (panic "la repartija no tiene gasto") accion

enRepartijaDelClaim :: ULID -> (UbicacionDeRepartija -> ULID -> Pg a) -> Pg a
enRepartijaDelClaim claimId accion =
  fetchUbicacionDeClaim claimId >>= maybe (panic "el claim no tiene gasto") (\ubicacion -> accion ubicacion claimId)

saveRepartijaClaimValido :: Actor -> UbicacionDeRepartija -> RepartijaClaim -> Pg RepartijaForFrontend
saveRepartijaClaimValido actor ubicacion claim =
  saveRepartijaClaim actor ubicacion claim >>= either (panic . show) pure
