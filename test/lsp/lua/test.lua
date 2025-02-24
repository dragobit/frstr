vim.filetype.add({ extension = { tree = "forester" } })

-- vim.cmd(":cd forest")
vim.cmd(":pwd")

local bufnr = vim.api.nvim_get_current_buf()
vim.api.nvim_win_set_buf(0, bufnr)

local id = vim.lsp.start({
	name = "forester-lsp",
	cmd = { "../../_build/install/default/bin/forester", "lsp" },
	root_dir = vim.fs.root(0, { "forest.toml" }),
})

vim.print(vim.inspect(vim.lsp.get_client_by_id(id).capabilities))
