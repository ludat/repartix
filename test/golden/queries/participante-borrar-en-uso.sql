-- db.write
DELETE FROM "participantes" AS "delete_target" WHERE (("delete_target"."id") = ('01KDVDNA000000000000000004')) AND (("delete_target"."grupo__id") = ('01KDVDNA000000000000000001')) RETURNING "id", "nombre";
