Tools for AI Agents
===================

*SuperBOL* gives AI agents (e.g. coding assistants) tools to find their way in
COBOL programs, from what its LSP server knows of them:

* **outline** of a program: its divisions, sections, paragraphs, and data items,
  with their line ranges;
* **symbol search**: programs, sections, paragraphs, and data items of the
  workspace, by name;
* **problems**: errors and warnings that SuperBOL reports;
* **project settings**: dialect, source format, and where copybooks are.

Outputs are text meant for language models: agents can use these tools instead
of reading whole files, which COBOL programs make costly.

In Visual Studio Code
---------------------

With Visual Studio Code 1.101 or later, the extension makes the tools
available to agents, e.g. Copilot in agent mode.  They can also be referred to
in prompts: :code:`#cobolOutline`, :code:`#cobolSymbol`,
:code:`#cobolProblems`, and :code:`#cobolSettings`.

Other agents: MCP server
------------------------

For other agents, :code:`superbol-free mcp` runs a `Model Context Protocol`_
(MCP) server that provides the same tools on its standard input and output.
The :code:`superbol-free` executable is built along with the LSP server; the
Visual Studio Code extension also ships it, in the :file:`_dist` directory of
the installed extension (e.g. :file:`superbol-linux-x64`).

Agents start the server themselves, from the root directory of the workspace
by default.  For instance, with Claude Code:

.. code-block:: shell

    claude mcp add superbol -- superbol-free mcp

Most other agents take a JSON configuration such as:

.. code-block:: json

    {
      "mcpServers": {
        "superbol": { "command": "superbol-free", "args": ["mcp"] }
      }
    }

The server takes the following options:

* :code:`--workspace DIR`: root directory of the workspace (the current
  directory by default);
* :code:`--client-settings JSON`: settings for projects that have no
  :file:`superbol.toml` file, as Visual Studio Code gives them with its
  :code:`superbol.cobol` settings (e.g. :code:`'{"dialect": "ibm"}'`);
* :code:`--encoding ENCODING`: decode files as Visual Studio Code does with
  this value of its :code:`files.encoding` setting;
* :code:`--storage-directory DIR`, :code:`--no-caching`, and
  :code:`--force-syntax-diagnostics`, as for :code:`superbol-free lsp`.

Symbol search and problems only cover the files whose analysis SuperBOL has
cached: those that the Visual Studio Code extension has analyzed, or that
:code:`superbol-free cache analyze --walk-project` analyzes.  The MCP server only
finds these analyses if it uses the same settings and encoding.  There is
nothing to do for this in workspaces opened with Visual Studio Code: the
language server saves the :code:`superbol.cobol` settings and the encoding that
the editor uses, including those from user settings, in
:file:`_superbol/client-settings.json` in each workspace folder.
:code:`superbol-free mcp` and :code:`superbol-free cache analyze` use them when they
are not given :code:`--client-settings` or :code:`--encoding`.  They read this
file when they start: restart the MCP server after changing settings.  As
usual, the COBOL settings of a :file:`superbol.toml` file take precedence.

Caches that are not in the project (setting
:code:`superbol.cacheInGlobalStorage`) need the same
:code:`--storage-directory` option.  The language server does not save settings
in the project either in this case: also give :code:`--client-settings` and
:code:`--encoding` the values that the editor uses.

The server stores the analyses of the files its tools open, but never rewrites caches as a
whole, so that it can run along with an editor.  Their outputs tell how many
of the COBOL programs of the workspace they cover (copybooks being covered
through the programs that include them), and how to analyze the others, so
that agents do not conclude from incomplete results.

Problems of a given file are always those of its current contents: the MCP
server analyzes the file if needed, and in Visual Studio Code the tool fails if
the file is neither open nor analyzed since its last change.  Copybooks are only
checked as part of the analyzed programs that include them.

When some settings cannot be applied (e.g. the configuration of the dialect is
not found, or :file:`superbol.toml` is invalid), SuperBOL uses other settings
instead.  The outputs of the tools then start with a warning that tells why, as
results may be wrong.  The MCP server reloads :file:`superbol.toml` whenever it
changes; only changes to its own options, or to the settings saved by the
editor, take a restart.

Without Visual Studio Code, in a workspace that has no :file:`superbol.toml`
file, give
:code:`superbol-free cache analyze` the root directory of the workspace with
:code:`--project-root`: otherwise, it considers the directory of each file as
the root of a separate project, and the MCP server does not find their
analyses.  For instance, from the root directory of the workspace:

.. code-block:: shell

    superbol-free cache analyze --project-root . --walk-project \
      --client-settings '{"dialect": "gnucobol", "copybooks": [{"dir": "copybooks"}]}'
    superbol-free mcp \
      --client-settings '{"dialect": "gnucobol", "copybooks": [{"dir": "copybooks"}]}'

.. _Model Context Protocol: https://modelcontextprotocol.io
