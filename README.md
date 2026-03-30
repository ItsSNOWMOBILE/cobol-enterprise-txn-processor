# Enterprise Financial Transaction Processor

A batch financial transaction processing system written in COBOL,
replicating mainframe banking architecture.

## Programs

- `TXNVAL00` - Input Validation
- `TXNPRC00` - Transaction Processing
- `LEDGR00`  - General Ledger
- `RECON00`  - Reconciliation
- `REGRPT00` - Regulatory Reports
- `AUDIT00`  - Audit Trail

## Prerequisites

- GnuCOBOL 3.x or higher
- Bash

## Running

```bash
chmod +x scripts/run-pipeline.sh
./scripts/run-pipeline.sh
```
