# 🏦 Repool - Decentralized Reinsurance Pool

> 🛡️ Spread insurance risks across a decentralized network of participants

## 📖 Overview

Repool is a decentralized reinsurance platform built on Stacks blockchain that allows users to create insurance pools, participate as reinsurers, and collectively manage claims through a democratic voting system.

## ✨ Features

- 🏗️ **Create Insurance Pools**: Set up custom insurance pools with configurable premium rates and coverage limits
- 💰 **Stake & Earn**: Participate in pools by staking STX tokens and earn from premiums
- 📋 **Submit Claims**: Pool participants can submit insurance claims with detailed descriptions
- 🗳️ **Democratic Voting**: Community-driven claim approval through decentralized voting
- 💳 **Wallet Management**: Built-in deposit/withdrawal system for managing funds

## 🚀 Getting Started

### Prerequisites

- Clarinet CLI installed
- Stacks wallet with STX tokens

### 🔧 Installation

```bash
git clone <repository-url>
cd repool
clarinet check
```

### 🎯 Usage

#### 1. Deposit Funds
```clarity
(contract-call? .Repool deposit u1000000)
```

#### 2. Create an Insurance Pool
```clarity
(contract-call? .Repool create-pool "Auto Insurance" u100 u5000000)
```

#### 3. Join a Pool as Reinsurer
```clarity
(contract-call? .Repool join-pool u1 u1000000)
```

#### 4. Submit a Claim
```clarity
(contract-call? .Repool submit-claim u1 u500000 "Car accident damage")
```

#### 5. Vote on Claims
```clarity
(contract-call? .Repool vote-on-claim u1 true)
```

#### 6. Process Claim Results
```clarity
(contract-call? .Repool process-claim u1)
```

## 📊 Read-Only Functions

- `get-pool`: Retrieve pool information
- `get-participant`: Get participant details in a pool
- `get-claim`: Fetch claim information
- `get-user-balance`: Check user's balance
- `get-pool-count`: Total number of pools
- `get-claim-count`: Total number of claims

## 🔒 Security Features

- ✅ Minimum stake requirements
- ✅ Voting deadlines (144 blocks ≈ 24 hours)
- ✅ One vote per participant per claim
- ✅ Automated claim processing based on majority vote
- ✅ Fund validation before payouts

## 🏗️ Contract Architecture

The contract uses several data structures:
- **Pools**: Store insurance pool configurations
- **Participants**: Track stakes and coverage amounts
- **Claims**: Manage claim submissions and voting
- **Balances**: Handle user fund management

## 🤝 Contributing

1. Fork the repository
2. Create your feature branch
3. Commit your changes
4. Push to the branch
5. Create a Pull Request

## 📄 License

This project is licensed under the MIT License.


