# hasql-pool

Provides a connection pool implementation with monitoring capabilities.

## Background reaper thread

Notice that when the pool is create it forks a manager thread (1s tick) that flushes `poolConnectionQueue`, closes entries past `agingTimeout` (max lifetime) or `idlenessTimeout`, and returns live ones. (Both timeouts are also checked lazily on checkout.)
It will be Stopped automatically via `poolReaperRef` when the `Pool` is garbage-collected.

### Lifecycle flowchart

```mermaid
flowchart TD
  Use(["use"]) --> |"`**waiting** +1`"| Avail{"Connection available in queue?"}

  Avail -->|Yes| Expired{"Can it be used right now?"}
  Expired -->|Yes| Slot(["`slot: **waiting** -1, **in_use** +1`"])

  Avail -->|No| Cap{"Try a new connection, capacity > 0?"}
  Cap -->|"Yes: capacity - 1"| New{"connected?"}
  New -->|"`Yes: **connected** + 1`"| Slot
  New -->|"`No: **capacity** + 1`"| Err(["`error: **waiting** -1`"])

  Cap -->|No| Wait{"`**Contention**: slot freed before timeout?`"}
  Wait -->|"`Yes: observe **pool wait time**`"| Avail
  Wait -->|"`No: observe **pool wait time**`"| Err


  Slot --> RunSucceed{"runSessionOnSlot: run successfully?"}
  RunSucceed -->|"Yes: mark to return"| ReleaseReturn(["`Connection back in the queue: **in_use** -1`"])
  RunSucceed -->|"No: mark to close"| ErrEx(["`Connection closed: **in_use** -1, **connected** - 1, **capaciy** +1`"])

  classDef contention fill:#FFF9C4,stroke:#E6C200,color:#333
  classDef error fill:#FFCDD2,stroke:#E57373,color:#333
  classDef success fill:#C8E6C9,stroke:#66BB6A,color:#333

  class Wait contention
  class Err,ErrEx error
  class Slot success
  class ReleaseReturn success
```
