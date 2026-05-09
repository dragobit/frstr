vim.lsp.log._set_filename("./lsp.log")

vim.filetype.add({ extension = { tree = "forester" } })

vim.api.nvim_create_autocmd("FileType", {
	pattern = "forester",
	group = vim.api.nvim_create_augroup("start_lsp", { clear = true }),
	callback = function()
		vim.lsp.start({
			name = "forester",
			cmd = { "forester", "lsp", "-vvv" },
			root_dir = vim.fn.getcwd(),
		})
	end,
})

local bufnr = vim.fn.bufadd("trees/index.tree")
vim.bo[bufnr].filetype = "forester"
vim.fn.bufload(bufnr)

vim.wait(3000, function()
	return #vim.diagnostic.get(bufnr) > 0
end, 100)

local diags = vim.diagnostic.get(bufnr)

for _, diag in pairs(diags) do
	local d = { severity = diag.severity, line = diag.lnum, column = diag.col, message = diag.message }
	vim.print(d)
end
