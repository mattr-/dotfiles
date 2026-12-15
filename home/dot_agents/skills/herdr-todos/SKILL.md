---
name: herdr-todos
description: Add a user-visible todo to the current Herdr tab. Use when the user explicitly asks you to add, remember, or track an item in their Herdr todo panel.
---

# Herdr todos

Add a todo only when the user explicitly asks for it. Do not use the Herdr todo list for your own internal plan or task tracking.

The current process must be running in a Herdr terminal with `HC_TERMINAL_ID` set. Add one concise, single-line todo by running:

```sh
hc label "$HC_TERMINAL_ID" "herdr.todo=<todo text>"
```

Pass the complete `herdr.todo=<todo text>` value as one safely quoted shell argument. Keep the todo at most 500 characters. The Herdr sidebar consumes the label, assigns the item to this terminal's tab, and clears the label.

When adding multiple todos, add them one at a time. Before replacing an existing `herdr.todo` label, use `hc get "$HC_TERMINAL_ID"` and wait until the label has been cleared.
