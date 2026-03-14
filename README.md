# envault

A small TUI for storing env vars and generating `.env` content. Keep keys in a local vault, map required variable names to them, then copy the result to your clipboard.

## Requirements

- GHC and Cabal
- On Linux (for clipboard): `xclip` (e.g. `apt install xclip` or `dnf install xclip`)
- On macOS: `pbcopy` is built in

## Install globally

From the project directory:

```bash
cabal install
```

The binary is installed into Cabal’s bin directory (usually `~/.cabal/bin`). Make sure that directory is on your `PATH`:

```bash
export PATH="$HOME/.cabal/bin:$PATH"
```

To install into a specific directory:

```bash
cabal install --installdir=$HOME/.local/bin
```

Then ensure `$HOME/.local/bin` is on your `PATH`.

## Usage

Run:

```bash
envault
```

Vault file path: `~/.config/envault/vault` (created on first save).

### Main screen

- **j** / **k** — move down / up in the list  
- **gg** / **G** — first / last item  
- **a** — add a new key (name + value)  
- **d** — delete the selected key  
- **w** — save vault to disk  
- **n** — paste required env var names (next step for generating .env)  
- **q** or **Esc** — quit  

### Add key (after **a**)

- Line 1: key **name**
- Line 2 and below: **value** (can be multiple lines)
- **Enter** on the second line (or after) — save and return to main screen  
- **Esc** — cancel  

### Paste required vars (after **n**)

- Paste or type variable names, one per line (e.g. `API_KEY`, `DATABASE_URL`).
- **Enter** again when done — go to mapping screen.  
- **Esc** — cancel  

### Mapping screen

Two columns: **Required \| Mapped to** (left) and **Saved env vars** (right). You choose which vault key fills each required name.

- **h** / **l** or **←** / **→** — switch focus between left and right column  
- **j** / **k** or **↑** / **↓** — move inside the focused list  
- **d** — clear the mapping for the current row (left column focused)  
- **i** or **a** — insert mode: type the vault variable name for the current row  
- **Esc** (from insert) — back to normal mode  
- **Enter** (right column) — set mapping: selected required var ← selected vault var  
- **g** or **w** — generate env content and **copy to clipboard** (no file is written)  
- **Esc** — back to main screen  

If a `.env.example` exists in the current directory, the generated text follows its structure and comments; otherwise it’s plain `KEY=value` lines from your mapping.

After **g** or **w**, paste (e.g. Cmd+V / Ctrl+V) into a `.env` file or another app.

## Vault file

Stored at `~/.config/envault/vault`. Format is internal (key=value with a record separator). No encryption; keep the file and directory permissions restrictive if you care about secrecy.
