local app_sync_seconds = "0.2"

return function(session_id, window_id)
  local waited = assert(rex.exec({ "sleep", app_sync_seconds }))
  assert(waited.ok, waited.stderr)
  rex.client.queue("session.select", { session_id = session_id, window_id = window_id })
end
