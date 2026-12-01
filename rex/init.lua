-- Rex configuration (~/.config/rex/init.lua)

-- Parse an RFC 3339 timestamp (e.g. "2026-12-01T02:48:02.123456Z") into Unix seconds.
local function parse_rfc3339(ts)
  if type(ts) ~= "string" then return nil end
  local y, m, d, H, M, S, frac, tz = ts:match(
    "^(%d%d%d%d)%-(%d%d)%-(%d%d)[Tt](%d%d):(%d%d):(%d%d)(%.?%d*)([Zz+-].*)$"
  )
  if not y then return nil end

  y, m, d = tonumber(y), tonumber(m), tonumber(d)
  H, M, S = tonumber(H), tonumber(M), tonumber(S)
  local subsec = (frac ~= "" and tonumber("0" .. frac)) or 0

  local offset = 0
  if tz ~= "Z" and tz ~= "z" then
    local sign, oh, om = tz:match("^([+-])(%d%d):(%d%d)$")
    if not sign then return nil end
    offset = (tonumber(oh) * 3600 + tonumber(om) * 60) * (sign == "+" and 1 or -1)
  end

  -- Howard Hinnant's civil-to-days algorithm (UTC, independent of local TZ/DST).
  if m <= 2 then y = y - 1 end
  local era = math.floor(y / 400)
  local yoe = y - era * 400
  local doy = math.floor((153 * (m + (m > 2 and -3 or 9)) + 2) / 5) + d - 1
  local doe = yoe * 365 + math.floor(yoe / 4) - math.floor(yoe / 100) + doy
  local days = era * 146097 + doe - 719468

  return days * 86400 + H * 3600 + M * 60 + S - offset + subsec
end

-- Persist visited timestamps in a temp file so cycling works across action calls and reloads.
local function seen_file_path()
  local dir = os.getenv("TMPDIR") or "/tmp"
  if dir:sub(-1) ~= "/" then dir = dir .. "/" end
  return dir .. "rex-jump-activity-seen.json"
end

local function load_seen()
  local f = io.open(seen_file_path(), "r")
  if not f then return {} end
  local content = f:read("*a")
  f:close()
  if not content or content == "" then return {} end
  local decoded = rex.json.decode(content)
  if type(decoded) ~= "table" then return {} end
  return decoded
end

local function save_seen(seen)
  local encoded = rex.json.encode(seen)
  if not encoded then return end
  local f = io.open(seen_file_path(), "w")
  if not f then return end
  f:write(encoded)
  f:close()
end

-- States that need user attention are checked first; "working" is used as a fallback.
local ATTENTION_STATES = {
  blocked = true,
  error   = true,
  done    = true,
}

local function pick_oldest(candidates, seen)
  local oldest_unseen = nil
  local oldest_any    = nil

  for _, item in ipairs(candidates) do
    local seen_ts = seen[item.block_id]
    local is_unseen = (seen_ts == nil) or (item.latest_ts > seen_ts)

    if is_unseen then
      if oldest_unseen == nil or item.oldest_ts < oldest_unseen.oldest_ts then
        oldest_unseen = item
      end
    end
    if oldest_any == nil or item.oldest_ts < oldest_any.oldest_ts then
      oldest_any = item
    end
  end

  if oldest_unseen ~= nil then
    return oldest_unseen, false
  end
  return oldest_any, true
end

rex.action{
  name        = "jump_oldest_activity",
  title       = "Jump to Oldest Activity",
  description = "Cycle through terminal blocks with reported program activity from oldest to newest (blocked, error, or done first; otherwise working).",
  category    = "Activity",
  keywords    = "activity jump oldest next cycle blocked done error working agent",
  run         = function(ctx, args)
    local listed, list_err = rex.call("session.list")
    if list_err ~= nil then error(list_err, 0) end

    local seen = load_seen()
    local active_block_ids = {}
    local attention_candidates = {}
    local working_candidates   = {}

    for _, session in ipairs(listed.sessions or {}) do
      local blks, blk_err = rex.session.list_blocks{ session_id = session.session_id }
      if blk_err == nil and blks ~= nil then
        for _, block in ipairs(blks.blocks or {}) do
          if block.placement == "placed"
            and block.creator_name == "com.superlogical.terminal"
            and block.block_id ~= nil
          then
            local status, status_err = rex.call("block.method", {
              session_id = session.session_id,
              block_id   = block.block_id,
              method     = "program_status",
            })

            if status_err == nil and status ~= nil then
              local att_oldest, att_latest, att_state, att_updated_at
              local wrk_oldest, wrk_latest, wrk_updated_at

              for _, rec in ipairs(status.records or {}) do
                local ts = parse_rfc3339(rec.updated_at)
                if ts ~= nil then
                  if ATTENTION_STATES[rec.state] then
                    if att_oldest == nil or ts < att_oldest then
                      att_oldest     = ts
                      att_state      = rec.state
                      att_updated_at = rec.updated_at
                    end
                    if att_latest == nil or ts > att_latest then
                      att_latest = ts
                    end
                  elseif rec.state == "working" then
                    if wrk_oldest == nil or ts < wrk_oldest then
                      wrk_oldest     = ts
                      wrk_updated_at = rec.updated_at
                    end
                    if wrk_latest == nil or ts > wrk_latest then
                      wrk_latest = ts
                    end
                  end
                end
              end

              if att_oldest ~= nil or wrk_oldest ~= nil then
                active_block_ids[block.block_id] = true
              end

              -- Mark the block we're leaving as seen so we advance cleanly instead of bouncing back.
              if block.block_id == ctx.block_id then
                local cur_latest = att_latest or wrk_latest
                if cur_latest ~= nil then
                  seen[block.block_id] = cur_latest
                end
              else
                if att_oldest ~= nil then
                  table.insert(attention_candidates, {
                    oldest_ts  = att_oldest,
                    latest_ts  = att_latest,
                    session_id = session.session_id,
                    window_id  = block.window_id,
                    block_id   = block.block_id,
                    state      = att_state,
                    updated_at = att_updated_at,
                  })
                elseif wrk_oldest ~= nil then
                  table.insert(working_candidates, {
                    oldest_ts  = wrk_oldest,
                    latest_ts  = wrk_latest,
                    session_id = session.session_id,
                    window_id  = block.window_id,
                    block_id   = block.block_id,
                    state      = "working",
                    updated_at = wrk_updated_at,
                  })
                end
              end
            end
          end
        end
      end
    end

    -- Prune blocks that no longer report activity.
    for id in pairs(seen) do
      if not active_block_ids[id] then
        seen[id] = nil
      end
    end

    local pool = (#attention_candidates > 0) and attention_candidates or working_candidates
    local target, wrapped = pick_oldest(pool, seen)

    if target == nil then
      save_seen(seen)
      return { found = false }
    end

    -- If every active block in this tier was already visited, start a fresh cycle from target.
    if wrapped then
      seen = {}
    end
    seen[target.block_id] = target.latest_ts
    save_seen(seen)

    local _, focus_err = rex.session.focus_block{
      session_id = target.session_id,
      block_id   = target.block_id,
    }
    if focus_err ~= nil then error(focus_err, 0) end

    if ctx.client_id ~= nil and target.session_id ~= ctx.session_id then
      rex.client.queue("session.select", {
        session_id = target.session_id,
        window_id  = target.window_id,
      })
    end

    return {
      found      = true,
      wrapped    = wrapped,
      session_id = target.session_id,
      window_id  = target.window_id,
      block_id   = target.block_id,
      state      = target.state,
      updated_at = target.updated_at,
    }
  end,
}

-- Fits beside ⌘. (Toggle Activity) and ⌘⇧. (Dismiss Notice).
rex.bind("alt+cmd+.", "jump_oldest_activity")
