-- db.read
SELECT "t0"."res0" AS "res0", "t0"."res1" AS "res1" FROM (SELECT "t0"."id" AS "res0", "t0"."nombre" AS "res1", "t0"."moneda_por_defecto" AS "res2", "t0"."congelado_at" AS "res3" FROM "grupos" AS "t0" ORDER BY "t0"."id" DESC) AS "t0" WHERE ("t0"."res0") IN ('01KDVDNA000000000000000001');
