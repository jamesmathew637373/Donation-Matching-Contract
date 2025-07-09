# 🤝 Donation Matching Contract

A Clarity smart contract that enables **incentive-based giving** through donation matching campaigns. Every contribution gets matched by a designated matcher, amplifying the impact of donations! 💰✨

## 🌟 Features

- 🎯 **Campaign Creation**: Set up donation campaigns with custom goals and matching ratios
- 💎 **Flexible Matching**: Configure match ratios up to 200% (2:1 matching)
- 🏦 **Match Pool Management**: Matchers fund pools that automatically match donations
- ⏰ **Time-bound Campaigns**: Set campaign duration in blocks
- 👥 **Multi-donor Support**: Track up to 100 donors per campaign
- 💸 **Secure Withdrawals**: Beneficiaries withdraw after campaign ends
- 📊 **Progress Tracking**: Real-time campaign statistics and progress

## 🚀 Quick Start

### Creating a Campaign

```clarity
(contract-call? .donation-matching-contract create-campaign
  'SP2J6ZY48GV1EZ5V2V5RB9MP66SW86PYKKNRV9EJ7  ;; beneficiary
  'SP1HTBVD3JG9C05J7HBJTHGR0GGW7KXW28M5JS8QE  ;; matcher
  u1000000                                        ;; goal (1 STX)
  u100                                           ;; match-ratio (100% = 1:1)
  u1000                                          ;; duration (1000 blocks)
)
```

### Funding the Match Pool

```clarity
(contract-call? .donation-matching-contract fund-matching-pool
  u1        ;; campaign-id
  u500000   ;; amount (0.5 STX)
)
```

### Making a Donation

```clarity
(contract-call? .donation-matching-contract donate
  u1        ;; campaign-id
  u100000   ;; amount (0.1 STX)
)
```

## 📋 Contract Functions

### 🔧 Public Functions

| Function | Description | Who Can Call |
|----------|-------------|--------------|
| `create-campaign` | Create a new donation campaign | Anyone |
| `fund-matching-pool` | Add funds to campaign's match pool | Matcher only |
| `donate` | Make a donation to a campaign | Anyone |
| `withdraw-funds` | Withdraw raised funds after campaign ends | Beneficiary only |
| `withdraw-unused-match-funds` | Reclaim unused matching funds | Matcher only |
| `end-campaign` | Manually end an active campaign | Creator only |

### 📖 Read-Only Functions

| Function | Description |
|----------|-------------|
| `get-campaign` | Get campaign details |
| `get-donation` | Get specific donor's contribution |
| `get-campaign-donors` | Get list of all donors |
| `get-campaign-progress` | Get campaign progress and stats |
| `calculate-potential-match` | Preview match amount for donation |
| `get-campaign-stats` | Get comprehensive campaign statistics |

## 💡 How Matching Works

1. **Matcher funds the pool**: The designated matcher deposits STX into the campaign's matching pool
2. **Donors contribute**: When someone donates, the contract calculates the match amount based on the ratio
3. **Automatic matching**: If sufficient funds exist in the pool, the donation is matched instantly
4. **Pool depletion**: Matching continues until the pool is exhausted

### Match Ratio Examples

- `u50` = 50% matching (donate 1 STX, get 0.5 STX matched)
- `u100` = 100% matching (donate 1 STX, get 1 STX matched) 
- `u200` = 200% matching (donate 1 STX, get 2 STX matched)

## 🔒 Security Features

- ✅ **Role-based access**: Different permissions for creators, matchers, and beneficiaries
- ✅ **Time validation**: Campaigns have defined start/end blocks
- ✅ **Amount validation**: Prevents zero or invalid amounts
- ✅ **Double-spend protection**: Prevents multiple withdrawals
- ✅ **Pool management**: Matches limited by available pool funds

## 🎯 Use Cases

- 🏥 **Charity Fundraising**: Organizations match public donations
- 🎓 **Educational Funding**: Alumni match student donations
- 🌱 **Community Projects**: Local businesses match resident contributions
- 🚀 **Startup Crowdfunding**: Investors match public backing

## 📊 Error Codes

| Code | Constant | Description |
|------|----------|-------------|
| u100 | `err-owner-only` | Unauthorized access |
| u101

