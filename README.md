# 💰 Pay-Per-Use Escrow System

A smart contract system built on Stacks blockchain that enables secure recurring payments between clients and freelancers based on verified task completion.

## 🚀 Features

- ✅ **Escrow Creation**: Clients can create escrows with predefined task amounts and quantities
- 📝 **Task Submission**: Freelancers submit completed tasks with optional evidence
- ✔️ **Task Verification**: Clients verify task completion to release payments
- ⏰ **Auto-Release**: Payments automatically release after verification deadline
- 🔧 **Dispute Resolution**: Contract owner can resolve disputes between parties
- 💸 **Fund Withdrawal**: Clients can withdraw remaining funds after all tasks are completed

## 🛠️ Usage Instructions

### For Clients

1. **Create an Escrow**
   ```clarity
   (contract-call? .Pay-Per-Use-Escrow-System create-escrow 'SP2J6ZY48GV1EZ5V2V5RB9MP66SW86PYKKNRV9EJ7 1000000 10)
   ```
   - `freelancer`: Principal address of the freelancer
   - `amount-per-task`: STX amount per task (in microSTX)
   - `total-tasks`: Total number of tasks

2. **Verify Completed Tasks**
   ```clarity
   (contract-call? .Pay-Per-Use-Escrow-System verify-task u1 u1 true)
   ```
   - `escrow-id`: ID of the escrow
   - `task-id`: ID of the submitted task
   - `approve`: true to approve, false to dispute

3. **Withdraw Remaining Funds**
   ```clarity
   (contract-call? .Pay-Per-Use-Escrow-System withdraw-remaining-funds u1)
   ```

### For Freelancers

1. **Submit Completed Task**
   ```clarity
   (contract-call? .Pay-Per-Use-Escrow-System submit-task u1 u1 (some "evidence-hash-123"))
   ```
   - `escrow-id`: ID of the escrow
   - `task-id`: Sequential task number
   - `evidence-hash`: Optional proof of work completion

2. **Auto-Release Payment** (after verification deadline)
   ```clarity
   (contract-call? .Pay-Per-Use-Escrow-System auto-release-payment u1 u1)
   ```

### Read-Only Functions

- `get-escrow`: Get escrow details
- `get-task`: Get task submission details
- `get-escrow-balance`: Check remaining escrow balance
- `get-user-escrows`: Get all escrows for a user

## 🔄 Workflow

1. **Setup**: Client creates escrow with total payment deposited
2. **Work**: Freelancer completes and submits tasks
3. **Verification**: Client has 144 blocks (~24 hours) to verify each task
4. **Payment**: Funds release upon verification or auto-release after deadline
5. **Disputes**: Unresolved disputes can be handled by contract owner
6. **Completion**: Client withdraws any remaining funds after all tasks done

## ⚡ Key Parameters

- **Verification Deadline**: 144 blocks (~24 hours)
- **Maximum Escrows per User**: 100
- **Evidence Hash Length**: 64 characters (ASCII
