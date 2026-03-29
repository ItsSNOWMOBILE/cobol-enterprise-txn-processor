#!/bin/bash
###################################################################
# run-pipeline.sh - Enterprise Financial Transaction Processor
#
# Compiles all COBOL programs with GnuCOBOL and executes the
# full daily batch processing pipeline in sequence.
#
# Prerequisites:
#   - GnuCOBOL (cobc) installed and on PATH
#   - Run from the project root directory
#
# Usage:
#   ./scripts/run-pipeline.sh [--compile-only] [--run-only]
#
# Return codes follow mainframe conventions:
#   0  = Success
#   4  = Warning (non-fatal errors, e.g. validation rejections)
#   8  = Error (reconciliation failure)
#   12 = Severe (audit integrity compromised)
###################################################################

set -euo pipefail

# --- Configuration ---
PROJECT_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
SRC_DIR="${PROJECT_ROOT}/src/programs"
CPY_DIR="${PROJECT_ROOT}/src/copybooks"
BIN_DIR="${PROJECT_ROOT}/bin"
DATA_INPUT="${PROJECT_ROOT}/data/input"
DATA_WORK="${PROJECT_ROOT}/data/work"
DATA_OUTPUT="${PROJECT_ROOT}/data/output"

# ANSI colors
RED='\033[0;31m'
GREEN='\033[0;32m'
YELLOW='\033[1;33m'
BLUE='\033[0;34m'
CYAN='\033[0;36m'
NC='\033[0m'

# --- Functions ---

print_banner() {
    echo ""
    echo -e "${CYAN}================================================================${NC}"
    echo -e "${CYAN}  ENTERPRISE FINANCIAL TRANSACTION PROCESSING SYSTEM${NC}"
    echo -e "${CYAN}  Daily Batch Run - $(date '+%Y-%m-%d %H:%M:%S')${NC}"
    echo -e "${CYAN}================================================================${NC}"
    echo ""
}

print_step() {
    local step_num=$1
    local step_name=$2
    local program=$3
    echo ""
    echo -e "${BLUE}--- Step ${step_num}/6: ${step_name} (${program}) ---${NC}"
}

print_result() {
    local rc=$1
    local program=$2
    if [ "$rc" -eq 0 ]; then
        echo -e "${GREEN}  [PASS] ${program} completed successfully (RC=0)${NC}"
    elif [ "$rc" -le 4 ]; then
        echo -e "${YELLOW}  [WARN] ${program} completed with warnings (RC=${rc})${NC}"
    else
        echo -e "${RED}  [FAIL] ${program} failed (RC=${rc})${NC}"
    fi
}

setup_directories() {
    echo -e "${BLUE}Setting up directories...${NC}"
    mkdir -p "${BIN_DIR}"
    mkdir -p "${DATA_INPUT}"
    mkdir -p "${DATA_WORK}"
    mkdir -p "${DATA_OUTPUT}"

    # Copy sample data to input if not already there
    if [ ! -f "${DATA_INPUT}/transactions.dat" ]; then
        if [ -f "${PROJECT_ROOT}/data/sample/transactions.dat" ]; then
            cp "${PROJECT_ROOT}/data/sample/transactions.dat" \
               "${DATA_INPUT}/transactions.dat"
            echo "  Copied sample transactions to input"
        else
            echo -e "${RED}ERROR: No transaction data found${NC}"
            exit 1
        fi
    fi

    if [ ! -f "${DATA_INPUT}/accounts.dat" ]; then
        if [ -f "${PROJECT_ROOT}/data/sample/accounts.dat" ]; then
            cp "${PROJECT_ROOT}/data/sample/accounts.dat" \
               "${DATA_INPUT}/accounts.dat"
            echo "  Copied sample accounts to input"
        else
            echo -e "${RED}ERROR: No account data found${NC}"
            exit 1
        fi
    fi

    # Clean work directory
    rm -f "${DATA_WORK}"/*
    echo "  Work directory cleaned"
}

compile_programs() {
    echo ""
    echo -e "${BLUE}Compiling COBOL programs...${NC}"
    echo ""

    local programs=(
        "TXNVAL00"
        "TXNPRC00"
        "LEDGR00"
        "RECON00"
        "REGRPT00"
        "AUDIT00"
    )

    local compile_errors=0

    for prog in "${programs[@]}"; do
        echo -n "  Compiling ${prog}.cbl ... "
        if cobc -x -o "${BIN_DIR}/${prog}" \
                -I "${PROJECT_ROOT}" \
                "${SRC_DIR}/${prog}.cbl" 2>/dev/null; then
            echo -e "${GREEN}OK${NC}"
        else
            echo -e "${RED}FAILED${NC}"
            # Retry with verbose output
            echo "  Retrying with diagnostics:"
            cobc -x -o "${BIN_DIR}/${prog}" \
                 -I "${PROJECT_ROOT}" \
                 "${SRC_DIR}/${prog}.cbl" || true
            compile_errors=$((compile_errors + 1))
        fi
    done

    if [ "$compile_errors" -gt 0 ]; then
        echo ""
        echo -e "${RED}ERROR: ${compile_errors} program(s) failed to compile${NC}"
        exit 1
    fi

    echo ""
    echo -e "${GREEN}All programs compiled successfully${NC}"
}

run_pipeline() {
    local max_rc=0
    local step_rc=0

    # Step 1: Input Validation
    print_step 1 "Input Validation" "TXNVAL00"
    cd "${PROJECT_ROOT}"
    set +e
    "${BIN_DIR}/TXNVAL00"
    step_rc=$?
    set -e
    print_result $step_rc "TXNVAL00"
    [ $step_rc -gt $max_rc ] && max_rc=$step_rc

    # Step 2: Transaction Processing
    print_step 2 "Transaction Processing" "TXNPRC00"
    set +e
    "${BIN_DIR}/TXNPRC00"
    step_rc=$?
    set -e
    print_result $step_rc "TXNPRC00"
    [ $step_rc -gt $max_rc ] && max_rc=$step_rc

    # Step 3: Ledger Posting
    print_step 3 "General Ledger Posting" "LEDGR00"
    set +e
    "${BIN_DIR}/LEDGR00"
    step_rc=$?
    set -e
    print_result $step_rc "LEDGR00"
    [ $step_rc -gt $max_rc ] && max_rc=$step_rc

    # Step 4: Reconciliation
    print_step 4 "End-of-Day Reconciliation" "RECON00"
    set +e
    "${BIN_DIR}/RECON00"
    step_rc=$?
    set -e
    print_result $step_rc "RECON00"
    [ $step_rc -gt $max_rc ] && max_rc=$step_rc

    # Step 5: Regulatory Reporting
    print_step 5 "Regulatory Report Generation" "REGRPT00"
    set +e
    "${BIN_DIR}/REGRPT00"
    step_rc=$?
    set -e
    print_result $step_rc "REGRPT00"
    [ $step_rc -gt $max_rc ] && max_rc=$step_rc

    # Step 6: Audit Consolidation
    print_step 6 "Audit Trail Consolidation" "AUDIT00"
    set +e
    "${BIN_DIR}/AUDIT00"
    step_rc=$?
    set -e
    print_result $step_rc "AUDIT00"
    [ $step_rc -gt $max_rc ] && max_rc=$step_rc

    return $max_rc
}

print_summary() {
    local final_rc=$1
    echo ""
    echo -e "${CYAN}================================================================${NC}"
    echo -e "${CYAN}  PIPELINE EXECUTION SUMMARY${NC}"
    echo -e "${CYAN}================================================================${NC}"
    echo ""
    echo "  Completed: $(date '+%Y-%m-%d %H:%M:%S')"
    echo ""
    echo "  Output files:"
    echo "    - data/output/validation-errors.rpt"
    echo "    - data/output/reconciliation.rpt"
    echo "    - data/output/regulatory-reports.rpt"
    echo "    - data/output/audit-integrity.rpt"
    echo "    - data/output/master-audit-trail.dat"
    echo ""

    if [ "$final_rc" -eq 0 ]; then
        echo -e "  ${GREEN}Overall Status: SUCCESS (RC=0)${NC}"
    elif [ "$final_rc" -le 4 ]; then
        echo -e "  ${YELLOW}Overall Status: WARNING (RC=${final_rc})${NC}"
    elif [ "$final_rc" -le 8 ]; then
        echo -e "  ${RED}Overall Status: ERROR (RC=${final_rc})${NC}"
    else
        echo -e "  ${RED}Overall Status: SEVERE (RC=${final_rc})${NC}"
    fi

    echo ""
    echo -e "${CYAN}================================================================${NC}"
}

# --- Main ---

COMPILE_ONLY=false
RUN_ONLY=false

for arg in "$@"; do
    case $arg in
        --compile-only) COMPILE_ONLY=true ;;
        --run-only)     RUN_ONLY=true ;;
        --help|-h)
            echo "Usage: $0 [--compile-only] [--run-only]"
            exit 0
            ;;
    esac
done

print_banner
setup_directories

if [ "$RUN_ONLY" = false ]; then
    compile_programs
fi

if [ "$COMPILE_ONLY" = true ]; then
    echo ""
    echo -e "${GREEN}Compilation complete. Use --run-only to execute.${NC}"
    exit 0
fi

set +e
run_pipeline
FINAL_RC=$?
set -e

print_summary $FINAL_RC
exit $FINAL_RC
