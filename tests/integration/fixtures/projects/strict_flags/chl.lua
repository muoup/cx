package("strict_flags")

local strict = profile("strict")
strict:strict("explicit-return")
local inherited = profile("inherited", strict)
local relaxed = profile("relaxed", inherited)
relaxed:strict("explicit-return", false)

target("native", "executable"):match("native.c")
target("chloro", "executable"):match("missing.chl")
target("staged", "executable"):match("dropped_staged_return.chl")
