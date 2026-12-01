local util = require "util"

local M = {}

local function nmax(t: {integer:integer}): integer
    local km, vm = 0, 0
    for k, v in pairs(t) do
        if v > vm then
            km, vm = k, v
        end
    end
    return km
end

local function nmin(t: {integer:integer}): integer
    local km, vm = 0, math.huge
    for k, v in pairs(t) do
        if v < vm then
            km, vm = k, v
        end
    end
    return km
end

function M.run(input_fn: string, part: integer) : integer
    -- if part == 2 then return 0 end
    local ints = util.parse_integers(util.read_file(input_fn))
    local t: {integer:integer} = {}
    for _, i in ipairs(ints) do
        t[i] = (t[i] or 0) + 1
    end
    local r = 1
    local f = part == 2 and nmin or nmax
    for _ = 1, 3 do
        local k = f(t)
        t[k] = nil
        r = r * k
    end
    return r
end

return M
