# 🏛️ PolicyPulse

> 📊 On-Chain Policy Tracker for Community Updates & Feedback

PolicyPulse is a decentralized platform built on Stacks blockchain that enables communities to create, track, and provide feedback on policies in a transparent and immutable way.

## ✨ Features

- 📝 **Create Policies**: Submit new policy proposals with detailed descriptions
- 🗳️ **Community Voting**: Vote for or against policies with transparent results
- 📈 **Policy Updates**: Track real-time updates from policy creators
- 👤 **User Profiles**: Build reputation through participation
- 🔒 **Immutable Records**: All data stored permanently on-chain
- 📊 **Analytics**: View voting summaries and policy statistics

## 🚀 Getting Started

### Prerequisites

- [Clarinet](https://github.com/hirosystems/clarinet) installed
- Stacks wallet for interaction

### Installation

```bash
git clone <repository-url>
cd PolicyPulse
clarinet check
```

### Deployment

```bash
clarinet deploy --testnet
```

## 📖 Usage

### Creating a Policy

```clarity
(contract-call? .PolicyPulse create-policy 
  "Climate Action Plan" 
  "Comprehensive plan to reduce carbon emissions by 50% over 5 years")
```

### Voting on a Policy

```clarity
;; Vote FOR a policy (policy-id: 1)
(contract-call? .PolicyPulse vote-on-policy u1 true)

;; Vote AGAINST a policy
(contract-call? .PolicyPulse vote-on-policy u1 false)
```

### Adding Policy Updates

```clarity
(contract-call? .PolicyPulse add-policy-update u1 
  "Phase 1 implementation begins next month with renewable energy initiatives")
```

### Creating User Profile

```clarity
(contract-call? .PolicyPulse create-user-profile "PolicyMaker2024")
```

## 🔍 Read-Only Functions

### Get Policy Information

```clarity
(contract-call? .PolicyPulse get-policy u1)
```

### Check Vote Summary

```clarity
(contract-call? .PolicyPulse get-policy-vote-summary u1)
```

### View User Profile

```clarity
(contract-call? .PolicyPulse get-user-profile 'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM)
```

## 🏗️ Contract Structure

### Data Maps
- **policies**: Store policy details, votes, and metadata
- **policy-votes**: Track individual user votes
- **policy-updates**: Store policy update history
- **user-profiles**: Manage user reputation and statistics

### Key Functions
- `create-policy`: Submit new policy proposals
- `vote-on-policy`: Cast votes on existing policies
- `add-policy-update`: Add updates to policies (creator only)
- `update-policy-status`: Change policy status
- `close-policy`: Deactivate a policy

## 🛡️ Security Features

- ✅ Creator-only policy modifications
- ✅ One vote per user per policy
- ✅ Input validation on all functions
- ✅ Proper error handling
- ✅ Immutable voting records

## 🎯 Use Cases

- 🏛️ **Government Transparency**: Track public policy proposals
- 🏢 **Corporate Governance**: Company policy feedback
- 🎓 **Educational Institutions**: Student body policy voting
- 🏘️ **Community Organizations**: Local initiative tracking
- 🌍 **DAOs**: Decentralized governance proposals

## 📊 Error Codes

- `u100`: Not authorized
- `u101`: Policy not found
- `u102`: Invalid input
- `u103`: Already voted
- `u104`: Policy closed

## 🤝 Contributing

1. Fork the repository
2. Create your feature branch
3. Commit your changes
4. Push to the branch
5. Create a Pull Request

## 📄 License

This project is open source and available under the MIT License.

---


