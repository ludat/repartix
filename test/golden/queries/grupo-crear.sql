-- db.write
INSERT INTO "grupos"("id", "nombre", "moneda_por_defecto", "congelado_at") VALUES ('01KDVDNA00000000000000000P', 'Viaje', 'ARS', null);
INSERT INTO "participantes"("id", "grupo__id", "nombre", "user__id", "datos_de_cobro") VALUES ('01KDVDNA00000000000000000Q', '01KDVDNA00000000000000000P', 'Ana', null, null);
INSERT INTO "eventos_grupo"("id", "grupo__id", "tipo", "entidades", "actor_user_id", "actor_participante_id", "payload", "ocurrido_at") VALUES ('01KDVDNA00000000000000000R', '01KDVDNA00000000000000000P', 'grupo.creado.v1', ARRAY['01KDVDNA00000000000000000P'], null, '01KDVDNA00000000000000000Q', '{"monedaPorDefecto":"ARS","nombre":"Viaje","participantes":[{"participante":{"id":"01KDVDNA00000000000000000Q","nombre":"Ana"},"userId":null}]}'::jsonb, '2026-01-01 00:00:05Z');
