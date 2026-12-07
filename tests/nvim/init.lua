-- Isolated Neovim harness: load a generated plugins.lua and report what lazy.nvim
-- actually registered. No network, no touching your real config.
local out = assert(vim.env.MIVNIXL_OUT, "MIVNIXL_OUT unset")
local lazy_path = assert(vim.env.MIVNIXL_LAZY, "MIVNIXL_LAZY unset")

vim.opt.rtp:prepend(lazy_path)
require("lazy").setup(dofile(out), {
  install = { missing = false },
  checker = { enabled = false },
  ui = { size = { width = 10, height = 3 } },
})

local plugins = require("lazy.core.config").plugins
local names = {}
for name in pairs(plugins) do
  if name ~= "lazy.nvim" then
    names[#names + 1] = name
  end
end
table.sort(names)

print("MIVNIXL_LOADED " .. #names)
for _, n in ipairs(names) do
  print("  " .. n)
end
