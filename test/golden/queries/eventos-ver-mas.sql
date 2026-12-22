-- db.read
SELECT "t0"."id" AS "res0", "t0"."grupo__id" AS "res1", "t0"."tipo" AS "res2", "t0"."entidad_id" AS "res3", "t0"."actor_user_id" AS "res4", "t0"."actor_participante_id" AS "res5", "t0"."payload" AS "res6", "t0"."ocurrido_at" AS "res7" FROM "eventos_grupo" AS "t0" WHERE (("t0"."grupo__id") = ('01KDVDNA000000000000000001')) AND (("t0"."id") < ('01KDVDNA000000000000000003')) ORDER BY "t0"."id" DESC LIMIT 51;
SELECT "t0"."id" AS "res0" FROM "grupos" AS "t0" WHERE ("t0"."id") = ('01KDVDNA000000000000000001');
