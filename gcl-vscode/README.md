# gcl-vscode
**gcl-vscode** is a formal verification environment for **Guarded Command Language (GCL)** that extends vscode with the **GCL Language Server**.

For more information, see also:
- [Guarded Command Language](https://en.wikipedia.org/wiki/Guarded_Command_Language)
- [Hoare Logic](https://en.wikipedia.org/wiki/Hoare_logic)
- [GCL Language Server](https://github.com/scmlab/gcl)
- [old homepage](https://scmlab.github.io/guabao/)

## Standard Language Features
- Syntax highlighting
- Go to definition (`F12`)
- Type hints on hovers

## Verification-Specific Features
- **Syntax Check** and **Typecheck** on opening `.gcl` files.
- **Click-reduction** in proof obligations and Specification pre/postconditions. Click a highlighted expression to reduce it by one step. Specification reductions change the panel display; Refine continues to use the original conditions. Reload resets the display reductions.
- Commands
    - **GCL:Reload** (`ctrl+c ctrl+l`) typechecks the code and show hints about the specifications and proof obligations.
    - **GCL:Refine** (`ctrl+c ctrl+r`): (when a specification is being focused by the cursor) typechecks the code in the specification and updates the specifications and proof obligations. 
- **Status Panel**, in the Secondary Side Bar (on the right by default), lists all the *specifications, proof obligations, warnings* and *errors*. It opens by itself the first time a `.gcl` file is active in a workspace; after that VS Code keeps your layout. Hide it with **View: Toggle Secondary Side Bar Visibility** (`ctrl+alt+b`, or `alt+cmd+b` on macOS), bring it back with **GCL: Show Panel**, and set `gcl-vscode.panel.autoShow` to `always` or `never` to change when it opens by itself. Requires VS Code 1.106 or later.
- **Inline Hints**, in the editor and around every specification, displays its pre- and post- conditions.

## Vim / Neovim Users
[VSCodeVim](https://marketplace.visualstudio.com/items?itemName=vscodevim.vim) and [vscode-neovim](https://marketplace.visualstudio.com/items?itemName=asvetliakov.vscode-neovim) bind `ctrl+c`, which blocks **GCL:Reload** (`ctrl+c ctrl+l`) and **GCL:Refine** (`ctrl+c ctrl+r`). To restore them, run **Preferences: Open Keyboard Shortcuts (JSON)** and add it in `[ ... ]`:

```json
    {
        "key": "ctrl+c ctrl+l",
        "command": "gcl.reload",
        "when": "editorLangId == gcl && !editorHasSelection && editorTextFocus"
    },
    {
        "key": "ctrl+c ctrl+r",
        "command": "gcl.refine",
        "when": "editorLangId == gcl && !editorHasSelection && editorTextFocus"
    }
```