local repo = vim.fn.fnamemodify(debug.getinfo(1, "S").source:sub(2), ":p:h:h:h")
local config = repo .. "/common/nvim/"
local function load_config(path)
  return dofile(config .. path)
end

local function equal(expected, actual)
  assert(vim.deep_equal(expected, actual), "expected " .. vim.inspect(expected) .. ", got " .. vim.inspect(actual))
end

local original_has = vim.fn.has
local original_readable = vim.fn.filereadable
local original_directory = vim.fn.isdirectory
local inherited_keys = {
  { "<leader><space>", "files" },
  { "<leader>ff", "files" },
  { "<leader>sg", "grep" },
  { "<leader>sw", "word" },
  { "<leader>sw", "selection", mode = "x" },
  { "<leader>sG", "grep cwd" },
}

for _, name in ipairs({ "omarchy", "nixos", "macos", "linux" }) do
  vim.fn.has = function(feature)
    return feature == "mac" and name == "macos" and 1 or 0
  end
  vim.fn.filereadable = function(path)
    return path == "/etc/NIXOS" and name == "nixos" and 1 or 0
  end
  vim.fn.isdirectory = function()
    -- An Omarchy checkout must not override a known NixOS/macOS host.
    return name ~= "linux" and 1 or 0
  end
  local platform = load_config("lua/config/platform.lua")
  equal({
    omarchy = name == "omarchy",
    nixos = name == "nixos",
    macos = name == "macos",
  }, platform)
  package.loaded["config.platform"] = platform
  vim.fn.has = original_has
  vim.fn.filereadable = original_readable
  vim.fn.isdirectory = original_directory

  local lsp = load_config("lua/plugins/lsp.lua")
  equal(true, lsp[1].opts.codelens.enabled)
  if platform.nixos then
    equal(false, lsp[1].opts.servers.nixd.mason)
    equal(false, lsp[1].opts.servers.marksman.mason)
    equal({}, lsp[2].opts.ensure_installed)

    local orig_nh_flake = vim.env.NH_FLAKE
    local orig_dotfiles_dir = vim.env.DOTFILES_DIR

    vim.env.NH_FLAKE = "/tmp/custom-flake"
    vim.env.DOTFILES_DIR = "/tmp/custom-dotfiles"
    local lsp_nh = load_config("lua/plugins/lsp.lua")
    equal('import (builtins.getFlake "/tmp/custom-flake").inputs.nixpkgs { }', lsp_nh[1].opts.servers.nixd.settings.nixd.nixpkgs.expr)

    vim.env.NH_FLAKE = nil
    vim.env.DOTFILES_DIR = "/tmp/custom-dotfiles/"
    local lsp_dotfiles = load_config("lua/plugins/lsp.lua")
    equal('import (builtins.getFlake "/tmp/custom-dotfiles/nixos").inputs.nixpkgs { }', lsp_dotfiles[1].opts.servers.nixd.settings.nixd.nixpkgs.expr)

    vim.env.DOTFILES_DIR = nil
    local lsp_default = load_config("lua/plugins/lsp.lua")
    equal(
      string.format('import (builtins.getFlake "%s").inputs.nixpkgs { }', vim.fn.expand("~/dotfiles/nixos")),
      lsp_default[1].opts.servers.nixd.settings.nixd.nixpkgs.expr
    )

    vim.env.NH_FLAKE = orig_nh_flake
    vim.env.DOTFILES_DIR = orig_dotfiles_dir
  elseif platform.macos then
    equal(false, lsp[1].opts.servers.gopls.mason)
    equal(false, lsp[1].opts.servers.nixd.enabled)
  elseif platform.omarchy then
    equal({ hls = { mason = false } }, lsp[1].opts.servers)
    equal(1, #lsp)
  else
    equal(nil, lsp[1].opts.servers)
    equal(1, #lsp)
  end

  local mason = load_config("lua/plugins/mason.lua")
  if platform.omarchy then
    equal(2, #mason)
    equal("mason-org/mason.nvim", mason[1][1])
    local opts = { ensure_installed = { "haskell-debug-adapter", "delve", "stylua" } }
    mason[1].opts(nil, opts)
    equal({ "delve", "stylua" }, opts.ensure_installed)
    opts = {}
    mason[1].opts(nil, opts)
    equal({}, opts.ensure_installed)

    local dap = mason[2]
    equal("jay-babu/mason-nvim-dap.nvim", dap[1])
    equal(true, dap.optional)
    for _, case in ipairs({
      { before = true, after = { exclude = { "haskell" } } },
      { before = { exclude = { "python" } }, after = { exclude = { "python", "haskell" } } },
      { before = { exclude = { "haskell" } }, after = { exclude = { "haskell" } } },
      { before = false, after = false },
      {}, -- An unset automatic_installation must remain unset.
    }) do
      opts = {
        ensure_installed = { "haskell", "delve" },
        automatic_installation = vim.deepcopy(case.before),
      }
      dap.opts(nil, opts)
      dap.opts(nil, opts)
      equal({ "delve" }, opts.ensure_installed)
      equal(case.after, opts.automatic_installation)
    end
    opts = {}
    dap.opts(nil, opts)
    equal({}, opts.ensure_installed)
    equal(nil, opts.automatic_installation)
  elseif platform.nixos then
    equal(1, #mason)
    local opts = { ensure_installed = { "delve", "haskell-debug-adapter", "stylua" } }
    mason[1].opts(nil, opts)
    equal({ "haskell-debug-adapter", "stylua" }, opts.ensure_installed)
  else
    equal({}, mason)
  end

  local colorscheme = load_config("lua/plugins/colorscheme.lua")
  if platform.omarchy then
    equal({}, colorscheme)
  else
    equal("nordic", colorscheme[3].opts.colorscheme)
  end
  equal(platform.omarchy, load_config("lua/plugins/fff.lua").enabled)

  local clipboard_calls = 0
  package.loaded["config.remote_clipboard"] = {
    setup = function()
      clipboard_calls = clipboard_calls + 1
    end,
  }
  vim.opt.relativenumber = true
  vim.g.autoformat = true
  vim.g.snacks_animate = true
  load_config("lua/config/options.lua")
  equal(platform.omarchy and 1 or 0, clipboard_calls)
  equal(true, vim.opt.relativenumber:get())
  equal(not platform.omarchy, vim.g.autoformat)
  equal(platform.omarchy, vim.g.snacks_animate)

  local calls = {}
  package.loaded["telescope.builtin"] = {
    live_grep = function(opts)
      calls.grep = opts
    end,
    find_files = function(opts)
      calls.files = opts
    end,
  }
  package.loaded["fff"] = {
    live_grep = function()
      calls.fff = true
    end,
  }
  _G.LazyVim = {
    pick = function(picker)
      equal("live_grep", picker)
      return function()
        calls.telescope = true
      end
    end,
  }
  local telescope = load_config("lua/plugins/telescope.lua")
  local snacks = telescope[2]
  equal("folke/snacks.nvim", snacks[1])
  equal({ "<leader>.", false }, snacks.keys[1])
  equal("<leader>bs", snacks.keys[2][1])
  local scratch_calls = 0
  _G.Snacks = {
    scratch = function()
      scratch_calls = scratch_calls + 1
    end,
  }
  snacks.keys[2][2]()
  equal(1, scratch_calls)

  local keys = telescope[1].keys(nil, vim.deepcopy(inherited_keys))
  local mappings = {}
  for _, key in ipairs(keys) do
    mappings[key[1]] = key[2]
  end
  for _, lhs in ipairs({ "<leader><space>", "<leader>ff", "<leader>sg", "<leader>sw" }) do
    equal(not platform.omarchy, mappings[lhs] ~= nil)
  end
  equal("grep cwd", mappings["<leader>sG"])

  mappings["<leader>sp"]()
  equal(platform.omarchy, calls.fff == true)
  equal(not platform.omarchy, calls.telescope == true)
  vim.api.nvim_buf_set_name(0, "")
  mappings["<leader>sd"]()
  equal(vim.fn.getcwd(), calls.grep.cwd)
  vim.api.nvim_buf_set_name(0, config .. "init.lua")
  mappings["<leader>sd"]()
  equal(config:sub(1, -2), calls.grep.cwd)
  for _, lhs in ipairs({ "<leader>.", "<leader>fD" }) do
    mappings[lhs]()
    equal(config:sub(1, -2), calls.files.cwd)
  end
  mappings["<leader>sB"]()
  equal(true, calls.grep.grep_open_files)
end

local toggle_key
_G.Snacks = {
  toggle = function()
    return {
      map = function(_, key)
        toggle_key = key
      end,
    }
  end,
}
local blame = load_config("lua/plugins/gitsigns-blame.lua").opts(nil, { signcolumn = false })
equal("<leader>uB", toggle_key)
equal(true, blame.current_line_blame)
equal(300, blame.current_line_blame_opts.delay)
equal(false, blame.signcolumn)

local extras = vim.json.decode(table.concat(vim.fn.readfile(config .. "lazyvim.json"), "\n")).extras
equal(22, #extras)
local sidekick = load_config("lua/plugins/sidekick.lua")[1].opts.cli
local keys = sidekick.win.keys
equal("<S-CR>", keys.shift_enter[1])
equal("<M-CR>", keys.ghostty_shift_enter[1])
local shift_enter = "\27[13;2u"
local tmux_command
local original_system = vim.system
vim.system = function(cmd)
  tmux_command = cmd
  return {
    wait = function()
      return { code = 0 }
    end,
  }
end
local tmux = {
  backend = "tmux",
  pane_id = function()
    return "%0"
  end,
}
keys.ghostty_shift_enter[2]({ parent = tmux })
vim.system = original_system
equal({ "tmux", "send-keys", "-l", "-t", "%0", shift_enter }, tmux_command)
local sent
local original_chan_send = vim.api.nvim_chan_send
vim.api.nvim_chan_send = function(job, text)
  sent = { job, text }
end
keys.shift_enter[2]({
  job = 42,
  is_running = function()
    return true
  end,
})
vim.api.nvim_chan_send = original_chan_send
equal({ 42, shift_enter }, sent)

local seen = {}
for _, extra in ipairs(extras) do
  assert(not seen[extra], "duplicate extra: " .. extra)
  seen[extra] = true
end
for _, extra in ipairs({
  "editor.overseer",
  "editor.telescope",
  "dap.core",
  "lang.go",
  "lang.haskell",
  "lang.zig",
}) do
  equal(true, seen["lazyvim.plugins.extras." .. extra])
end

print("Neovim configuration tests passed (Omarchy, NixOS, macOS, generic Linux)")
