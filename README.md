# Enterprise Financial Transaction Processor

A batch financial transaction processing system written in COBOL,
replicating mainframe banking architecture.

## Architecture

The system consists of 6 COBOL programs chained in a sequential pipeline:

```
TXNVAL00 --> TXNPRC00 --> LEDGR00 --> RECON00 --> REGRPT00 --> AUDIT00
Input        Transaction   General     End-of-Day   Regulatory   Audit Trail
Validation   Processing    Ledger      Reconcile    Reports      Consolidation
```

## Programs

| Program | Role | Description |
|---------|------|-------------|
| `TXNVAL00` | Input Validation | Validates formats, accounts, currencies, duplicates |
| `TXNPRC00` | Processing Engine | Deposits, withdrawals, transfers, fees, interest |
| `LEDGR00` | General Ledger | Double-entry bookkeeping with balance verification |
| `RECON00` | Reconciliation | Balance verification and anomaly detection |
| `REGRPT00` | Regulatory Reports | Daily summary, Basel III, BSA/AML |
| `AUDIT00` | Audit Trail | Consolidation and hash chain verification |

## Prerequisites

- GnuCOBOL 3.x or higher
- Bash

## Running

```bash
chmod +x scripts/run-pipeline.sh
./scripts/run-pipeline.sh
```
