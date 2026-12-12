# 🔧 KidLisp Development Tools

This directory contains utilities for KidLisp development and analysis.

## Available Tools

### `api-summary.mjs`
**Dynamic API analysis tool** - Generates a complete function inventory
```bash
node tools/api-summary.mjs
```
- Lists all 118 KidLisp functions across 12 categories
- Analyzes function distribution and prominence  
- Provides API balance reporting
- Useful for documentation and feature planning

### `local-llm-eval.mjs`
**Local model check** - Runs the `make` prompt against a model on this machine
```bash
node tools/local-llm-eval.mjs [model]
```
- Needs an OpenAI-compatible server (Ollama on `127.0.0.1:11434` by default)
- Reads each answer with the real KidLisp parser and flags unknown head words
- Parse-only: it does not evaluate or render the result

### `get-source.mjs`
**Source code extraction utility** - Retrieves KidLisp piece source code
```bash
node tools/get-source.mjs
```

### `source-tree.mjs`  
**Codebase analysis tool** - Analyzes project structure
```bash
node tools/source-tree.mjs
```

## Usage

All tools are designed to be run from the main `aesthetic-computer` directory:
```bash
cd /workspaces/aesthetic-computer
node kidlisp/tools/api-summary.mjs
```

## Development Notes

These tools help maintain KidLisp by:
- Tracking API completeness
- Documenting function relationships
- Analyzing implementation patterns
- Supporting documentation generation
