module Repartix.Persistence.Ubicar (
  enRepartija,
  enRepartijaDelClaim,
) where

import Protolude

import Repartix.Persistence (UbicacionDeRepartija, fetchUbicacionDeClaim, fetchUbicacionDeRepartija)
import Repartix.Persistence.Pg (Pg)
import Repartix.ULID (ULID)

enRepartija :: ULID -> (UbicacionDeRepartija -> Pg a) -> Pg a
enRepartija repartijaId accion =
  fetchUbicacionDeRepartija repartijaId >>= maybe (panic "la repartija no tiene gasto") accion

enRepartijaDelClaim :: ULID -> (UbicacionDeRepartija -> ULID -> Pg a) -> Pg a
enRepartijaDelClaim claimId accion =
  fetchUbicacionDeClaim claimId >>= maybe (panic "el claim no tiene gasto") (\ubicacion -> accion ubicacion claimId)
