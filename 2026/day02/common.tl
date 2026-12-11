local util = require "util"

local M = {}

local pattern = "roygbv"

local function dists(): {string:{string:integer}}
    local r: {string:{string:integer}} = {}
    local s = pattern .. pattern
    for i = 1, #pattern do
        local c = pattern:sub(i, i)
        local t: {string:integer} = {}
        for j = 1, #pattern do
            local c2 = pattern:sub(j, j)
            local n = s:find(c2, i + 1) - i
            t[c2] = n
        end
        r[c] = t
    end
    return r
end

function M.run(input_fn: string, part: integer) : integer
    local s = util.read_file(input_fn)
    local ds = dists()
    local d = 0
    local cur = "r"
    if part == 1 then
        for c in s:gmatch("%w") do
            d = d + ds[cur][c]
            cur = c
        end
    else
        local cs: {string:integer} = {}
        for c in pattern:gmatch("%w") do
            cs[c] = 0
        end
        local n = 0
        for c in s:gmatch("%w") do
            cs[c] = cs[c] + 1
            n = n + 1
        end
        local rds: {string:{integer:string}} = {}
        for k, v in pairs(ds) do
            local t: {integer:string} = {}
            for k2, v2 in pairs(v) do
                t[v2] = k2
            end
            rds[k] = t
        end
        for _ = 1, n do
            for j = 6, 1, -1 do
                local c2 = rds[cur][j]
                if cs[c2] > 0 then
                    d = d + j
                    cur = c2
                    cs[c2] = cs[c2] - 1
                    break
                end
            end
        end
    end
    return d
end

return M
