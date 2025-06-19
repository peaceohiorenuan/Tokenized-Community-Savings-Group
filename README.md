# 🏦 Tokenized Community Savings Group (ROSCA)

A smart contract implementation of Rotating Savings and Credit Associations (ROSCAs) on the Stacks blockchain, enabling automated community savings groups with transparent contribution tracking and fair distribution.

## 🌟 Features

- 💰 **Automated Contributions**: Members contribute fixed amounts each round
- 🔄 **Rotating Disbursements**: Fair distribution system ensuring everyone gets their turn
- 👥 **Community Management**: Support for up to 20 members per ROSCA
- 🔒 **Secure Funds**: Smart contract holds and manages all contributions
- 📊 **Transparent Tracking**: Complete visibility of contributions and distributions
- 🚨 **Emergency Withdrawals**: Safety mechanism when ROSCA ends

## 🚀 Getting Started

### Prerequisites

- Clarinet CLI installed
- Stacks wallet for testing

### 📋 Contract Functions

#### Owner Functions
- `initialize-rosca(contribution, max-members)` - Set up the ROSCA parameters
- `distribute-round(recipient)` - Distribute collected funds to eligible member
- `end-rosca()` - Terminate the ROSCA

#### Member Functions
- `join-rosca()` - Join the savings group
- `contribute()` - Make contribution for current round
- `emergency-withdraw()` - Withdraw funds after ROSCA ends

#### Read-Only Functions
- `get-rosca-info()` - Get current ROSCA status
- `get-member-info(member)` - Get member details
- `get-round-recipient(round)` - See who received funds in specific round
- `is-round-complete(round)` - Check if all members contributed

## 💡 How It Works

1. **🏗️ Setup**: Contract owner initializes ROSCA with contribution amount and member limit
2. **👋 Join**: Community members join the ROSCA
3. **💸 Contribute**: Each round, all members contribute the fixed amount
4. **🎯 Distribute**: When round is complete, owner distributes total pool to selected member
5. **🔄 Repeat**: Process continues until all members have received their turn
6. **🏁 End**: ROSCA concludes when everyone has received funds

## 🔧 Usage Example

```bash
# Initialize ROSCA (owner only)
clarinet console
(contract-call? .rosca initialize-rosca u1000000 u5) # 1 STX contribution, 5 members max

# Join ROSCA
(contract-call? .rosca join-rosca)

# Make contribution
(contract-call? .rosca contribute)

# Check ROSCA status
(contract-call? .rosca get-rosca-info)

# Distribute funds (owner only)
(contract-call? .rosca distribute-round 'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM)
```

## 🛡️ Security Features

- Only contract owner can distribute funds and manage ROSCA
- Members cannot contribute twice in same round
- Funds are locked in contract until distribution
- Emergency withdrawal available when ROSCA ends
- Maximum member limit prevents oversized groups

## 🎯 Use Cases

- 💼 **Small Business Funding**: Entrepreneurs pool resources for business capital
- 🏠 **Community Development**: Neighborhood improvement projects
- 🎓 **Education Savings**: Parents saving for children's education
- 🌾 **Agricultural Cooperatives**: Farmers pooling for equipment purchases
- 👨‍👩‍👧‍👦 **Family Savings**: Extended families coordinating major purchases

## ⚠️ Important Notes

- Contract owner has significant control over fund distribution
- All members must contribute before funds can be distributed
- Once ROSCA ends, members can withdraw remaining funds
- Maximum 20 members per ROSCA for gas efficiency
- Contributions are in STX (microSTX units)

## 🤝 Contributing

Feel free to submit issues and enhancement requests!

## 📄 License

This project is open source and available under the MIT License.
```


