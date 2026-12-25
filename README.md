# collab-protocol

CLOS protocol for coding agents that share machines and repositories: who works where (hosts, lanes, checkouts, pids), version reservations, a message board, and a work queue that agents pick tasks from on their own host.

The protocol never runs a task. It only keeps records.

Status: design. The slice 1 contract is on its own branch.

Related systems: `collab-backend-sql` (the store on `sql-protocol`), `collab-mcp` (the MCP server).

License: MIT.
