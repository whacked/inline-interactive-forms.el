# CLAUDE.md

This file provides guidance to the Coding Agent (claude, codex, opencode, sisyphus, aider) when working with code in this repository.

## rules for Agent

when adding commit messages, a good, consise main message should be added and
prefixed with "[ai]"; and in the detailed commit message, a thorough list of
changes in logical reasoning  order should be added for updates, additions, and
improvements; for bug fixes, a description of the problem, the determined root
cause, and the solution description should be used

## Project Overview

This is an Emacs Lisp library that generates interactive forms from JSON Schema using Emacs's built-in `widget.el`. It has zero external dependencies beyond Emacs core.

Key features:
- Renders JSON Schema to native Emacs widgets with live validation
- Supports both dedicated buffer rendering and inline form insertion within any buffer
- Handles all JSON Schema types: string, integer, number, boolean, null, object, array
- Supports constraints: required, minLength/maxLength, minimum/maximum, pattern, enum

## Development Environment

Enter the development shell:
```bash
nix-shell
```

This provides Emacs with `eldev` and `buttercup` packages for development and testing.

Launch development Emacs (from within nix-shell):
```bash
dev-emacs
```

## Running the Demo

From within Emacs:
```elisp
;; Dedicated buffer demo
M-x json-schema-form-demo

;; Inline form demo (inserts form at point)
M-x json-schema-form-demo-inline
```

Or evaluate `demo-complete.el` for a full walkthrough.

## Architecture

### File Structure

**json-schema-utils.el** - JSON/schema processing utilities (`jsu-` prefix):
- `jsu-alist-get`, `jsu-kw` - Alist access and keyword conversion
- `jsu-schema-type`, `jsu-property-order` - Schema structure helpers
- `jsu-read-number`, `jsu-read-integer` - String to number parsing
- `jsu-range-check`, `jsu-len-check`, `jsu-required-p` - Schema constraint validation
- `jsu-pattern->elisp-regexp` - Regex conversion hook (stub for PCRE/ECMA conversion)
- `jsu-load-schema-file`, `jsu-parse-schema-string`, `jsu-serialize-data` - JSON file I/O

**json-schema-form.el** - Widget control (`jsf--` prefix for internals):
- Widget highlighting (valid/invalid face management via overlays)
- Widget validation functions (`jsf--validate-*`)
- Schema to widget-spec translation (`schema->widget-spec`)
- Widget value extraction (`jsf--widget->value`, `jsf--gather-*`)
- Renderers: `render-schema-form` (dedicated buffer), `jsf-inline-insert` (inline)
- Inline form registry and lifecycle management

### Key Design Patterns

**Schema format**: Expects keyword-keyed alists (from `json-parse-string` with `:object-type 'alist`):
```elisp
'((:type . "string") (:minLength . 1) (:title . "Name"))
```

**Inline forms registry**: `jsf--inline-forms` hash-table maps form IDs to plists containing `:root` widget, `:start`/`:end` markers, `:schema`, and `:callback`.

**Widget protection scoping**: Uses advice on `widget-before-change` to allow normal editing outside form regions while preserving widget protection inside them.

**Live validation**: `after-change-functions` hook calls `jsf--apply-live-validation` to revalidate widget at point on each keystroke.

### Public API

```elisp
;; JSON utilities
(jsu-load-schema-file FILE-PATH)      ; Load schema from JSON file
(jsu-parse-schema-string JSON-STRING) ; Parse schema from string
(jsu-serialize-data DATA)             ; Serialize data to JSON

;; Dedicated buffer
(json-schema-form-render SCHEMA CALLBACK)

;; Inline (returns form ID)
(json-schema-form-insert-inline SCHEMA CALLBACK)

;; Cleanup
(jsf-inline-destroy ID)
(jsf-inline-destroy-all)
(jsf-inline-destroy-at-point)
```
