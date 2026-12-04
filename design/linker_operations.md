```mermaid
flowchart TD
    bound["BoundProgram"] --> literals
    subgraph construct["Linker::new"]
        literals["Build literal surfaces and seed every loaded file"] --> build["Build named module expressions and their operands"]
        build --> surface["Resolve literals, imports and lexical aliases<br/>Compose winners and retained obligations"]
        surface --> memo["Memoize each expression's receiver<br/>Reject an active expression revisit"]
        memo --> frozen["Freeze receivers, surfaces and checking seeds"]
    end
    frozen --> entry
    subgraph check["Linker::resolve"]
        entry["Require a complete entry surface"] --> seeds["Collect seeds<br/>Files and named literals include privates<br/>Named results and using providers seed their public surfaces"]
        seeds --> schedule["Schedule each definition once per receiver"]
        seeds -->|operand member steps| demand["Record each selection site and demanded member"]
        demand -->|winner and retained contracts| schedule
        schedule --> written["Open a written body or annotation in its receiver"]
        written -->|concrete selections| demand
        written --> reads["Store occurrence targets<br/>Record direct assumptions and projections"]
        schedule --> forward["Open a generated forwarder in its consumer"]
        forward -->|provider key| demand
        forward --> edges["Record concrete dependency edges"]
        reads -->|definition targets| edges
        edges -->|new targets| schedule
        schedule -->|worklist exhausted| order["Topologically sort definitions and reject cycles"]
        order --> closure["Trace dependents of symbolic reads<br/>Check each demanded winner and its retained contracts"]
    end
    closure -->|success| result["ResolvedProgram<br/>entry, linker, contextual reads and dependency-first order"]
```
