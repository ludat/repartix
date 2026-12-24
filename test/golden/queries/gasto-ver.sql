-- db.read
SELECT "t0"."id" AS "res0", "t0"."grupo__id" AS "res1", "t0"."nombre" AS "res2", "t0"."monto_en_unidades_minimas" AS "res3", "t0"."moneda" AS "res4", "t0"."distribucion_pagadores__id" AS "res5", "t0"."distribucion_deudores__id" AS "res6", "t0"."resumen" AS "res7", "t0"."fecha" AS "res8" FROM "pagos" AS "t0" WHERE (("t0"."id") = ('01KDVDNA000000000000000006')) AND (("t0"."grupo__id") = ('01KDVDNA000000000000000001'));
SELECT "t0"."id" AS "res0", "t0"."tipo" AS "res1" FROM "distribuciones" AS "t0" WHERE ("t0"."id") = ('01KDVDNA000000000000000007');
SELECT "t0"."id" AS "res0", "t0"."distribucion__id" AS "res1" FROM "distribuciones_partes" AS "t0" WHERE ("t0"."distribucion__id") = ('01KDVDNA000000000000000007');
SELECT "t0"."id" AS "res0", "t0"."distribucion__id" AS "res1", "t0"."participante__id" AS "res2", "t0"."monto_en_unidades_minimas" AS "res3", "t0"."cuota" AS "res4" FROM "distribuciones_partes_items" AS "t0" WHERE ("t0"."distribucion__id") = ('01KDVDNA000000000000000008');
SELECT "t0"."id" AS "res0", "t0"."tipo" AS "res1" FROM "distribuciones" AS "t0" WHERE ("t0"."id") = ('01KDVDNA00000000000000000A');
SELECT "t0"."id" AS "res0", "t0"."distribucion__id" AS "res1" FROM "distribuciones_partes" AS "t0" WHERE ("t0"."distribucion__id") = ('01KDVDNA00000000000000000A');
SELECT "t0"."id" AS "res0", "t0"."distribucion__id" AS "res1", "t0"."participante__id" AS "res2", "t0"."monto_en_unidades_minimas" AS "res3", "t0"."cuota" AS "res4" FROM "distribuciones_partes_items" AS "t0" WHERE ("t0"."distribucion__id") = ('01KDVDNA00000000000000000B');
