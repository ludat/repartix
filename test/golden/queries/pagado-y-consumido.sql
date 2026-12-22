-- db.read
SELECT "t0"."gasto__id" AS "res0", "t0"."participante__id" AS "res1", "t0"."grupo__id" AS "res2", "t0"."moneda" AS "res3", "t0"."pagado_en_unidades_minimas" AS "res4", "t0"."consumido_en_unidades_minimas" AS "res5" FROM "pagado_y_consumido_en_gasto" AS "t0" WHERE (("t0"."grupo__id") = ('01KDVDNA000000000000000001')) AND (("t0"."participante__id") = ('01KDVDNA000000000000000002'));
