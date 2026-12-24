-- db.read
SELECT "t0"."id" AS "res0", "t0"."nombre" AS "res1", "t0"."moneda_por_defecto" AS "res2", "t0"."congelado_at" AS "res3" FROM "grupos" AS "t0" WHERE ("t0"."id") = ('01KDVDNA000000000000000001');
SELECT "t0"."id" AS "res0", "t0"."grupo__id" AS "res1", "t0"."nombre" AS "res2", "t0"."user__id" AS "res3", "t0"."datos_de_cobro" AS "res4", "t1"."id" AS "res5", "t1"."email" AS "res6", "t1"."nombre" AS "res7", "t1"."created_at" AS "res8", "t1"."datos_de_cobro" AS "res9" FROM "participantes" AS "t0" LEFT JOIN "users" AS "t1" ON ("t1"."id") IS NOT DISTINCT FROM ("t0"."user__id") WHERE ("t0"."grupo__id") = ('01KDVDNA000000000000000001') ORDER BY "t0"."id" ASC;
SELECT "t0"."res0" AS "res0", "t0"."res1" AS "res1", "t0"."res2" AS "res2", "t0"."res3" AS "res3", "t0"."res4" AS "res4", "t0"."res5" AS "res5" FROM (SELECT "t0"."id" AS "res0", "t0"."grupo__id" AS "res1", "t0"."una_moneda" AS "res2", "t0"."otra_moneda" AS "res3", "t0"."un_monto_en_unidades_minimas" AS "res4", "t0"."otro_monto_en_unidades_minimas" AS "res5" FROM "tasas_de_cambio" AS "t0" ORDER BY "t0"."id" ASC) AS "t0" WHERE ("t0"."res1") = ('01KDVDNA000000000000000001');
SELECT DISTINCT "t0"."moneda" AS "res0" FROM "pagos" AS "t0" WHERE ("t0"."grupo__id") = ('01KDVDNA000000000000000001');

-- db.read
SELECT "t0"."res0" AS "res0", "t0"."res1" AS "res1", "t0"."res2" AS "res2", "t0"."res3" AS "res3", "t0"."res4" AS "res4", "t0"."res5" AS "res5", "t0"."res6" AS "res6" FROM (SELECT "t0"."id" AS "res0", "t0"."grupo__id" AS "res1", "t0"."participante_from__id" AS "res2", "t0"."participante_to__id" AS "res3", "t0"."monto_en_unidades_minimas" AS "res4", "t0"."moneda" AS "res5", "t0"."saldada_at" AS "res6" FROM "transferencias" AS "t0" ORDER BY "t0"."id" ASC) AS "t0" WHERE ("t0"."res1") = ('01KDVDNA000000000000000001');

-- db.read
SELECT "t0"."grupo__id" AS "res0", "t0"."participante__id" AS "res1", "t0"."moneda" AS "res2", CAST((COALESCE(SUM(("t0"."pagado_en_unidades_minimas") - ("t0"."consumido_en_unidades_minimas")), 0)) AS BIGINT) AS "res3" FROM "pagado_y_consumido_en_gasto" AS "t0" WHERE ("t0"."grupo__id") = ('01KDVDNA000000000000000001') GROUP BY "t0"."grupo__id", "t0"."participante__id", "t0"."moneda";

-- db.read
SELECT "t0"."grupo__id" AS "res0", COUNT(*) AS "res1", COALESCE(SUM(CASE WHEN (("t0"."resumen") -> ('errores')) = ('[]'::jsonb) THEN 0 ELSE 1 END), 0) AS "res2" FROM "pagos" AS "t0" WHERE ("t0"."grupo__id") = ('01KDVDNA000000000000000001') GROUP BY "t0"."grupo__id";
