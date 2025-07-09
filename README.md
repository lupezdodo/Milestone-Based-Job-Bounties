# 🎯 Milestone-Based Job Bounties Smart Contract

A Clarity smart contract that enables employers to post jobs with milestone-based payments, allowing contractors to earn partial payments as they complete project stages.

## ✨ Features

- 📋 **Job Posting**: Employers can create jobs with multiple milestones and pre-fund them
- 👥 **Contractor Applications**: Contractors can apply for jobs with proposals
- ✅ **Milestone Tracking**: Track progress through defined project stages
- 💰 **Progressive Payments**: Automatic payment release upon milestone approval
- 🔒 **Secure Escrow**: Funds are held in contract until milestones are completed

## 🚀 How It Works

1. **Employer Posts Job** 📝
   - Creates a job with title, description, and milestone breakdown
   - Pre-funds the contract with total payment amount
   - Job status: `open`

2. **Contractors Apply** 🙋‍♂️
   - Submit proposals for available jobs
   - Include work approach and timeline

3. **Employer Approves Contractor** 👍
   - Reviews applications and selects contractor
   - Job status changes to `in-progress`

4. **Milestone Workflow** 🔄
   - Contractor submits completed milestones
   - Employer reviews and approves milestones
   - Payments are automatically released upon approval

## 📋 Contract Functions

### Public Functions

#### `post-job`
```clarity
(post-job title description milestone-descriptions milestone-amounts)
```
Creates a new job with milestones and pre-funds the contract.

#### `apply-for-job`
```clarity
(apply-for-job job-id proposal)
```
Allows contractors to apply for jobs with a proposal.

#### `approve-contractor`
```clarity
(approve-contractor job-id contractor)
```
Employer approves a contractor for their job.

#### `submit-milestone`
```clarity
(submit-milestone milestone-id)
```
Contractor submits a completed milestone for review.

#### `approve-milestone`
```clarity
(approve-milestone milestone-id)
```
Employer approves a milestone and releases payment.

### Read-Only Functions

#### `get-job`
```clarity
(get-job job-id)
```
Retrieves job details by ID.

#### `get-milestone`
```clarity
(get-milestone milestone-id)
```
Retrieves milestone details by ID.

#### `get-job-application`
```clarity
(get-job-application job-id contractor)
```
Retrieves application details for a job and contractor.

## 🔧 Usage Example

### 1. Post a Job
```clarity
(contract-call? .milestone-based-job-bounties post-job
  "Build a DeFi Dashboard"
  "Create a user-friendly dashboard for DeFi analytics"
  (list "UI Design" "Backend API" "Integration Testing")
  (list u500000 u750000 u250000))
```

### 2. Apply for Job
```clarity
(contract-call? .milestone-based-job-bounties apply-for-job
  u1
  "I have 5 years of experience building DeFi applications...")
```

### 3. Approve Contractor
```clarity
(contract-call? .milestone-based-job-bounties approve-contractor
  u1
  'SP2J6ZY48GV1EZ5V2V5RB9MP66SW86PYKKNRV9EJ7)
```

### 4. Submit Milestone
```clarity
(contract-call? .milestone-based-job-bounties submit-milestone u1)
```

### 5. Approve Milestone
```clarity
(contract-call? .milestone-based-job-bounties approve-milestone u1)
```

## 🏗️ Project Structure

```
├── contracts/
│   └── Milestone-Based-Job-Bounties.clar
├── tests/
├── settings/
├── Clarinet.toml
└── README.md
```

## 🛠️ Development

### Prerequisites
- [Clarinet](https://github.com/hirosystems/clarinet) installed
- Node.js for testing

### Setup
```bash
# Clone the repository
git clone <repository-url>
cd milestone-based-job-bounties

# Run tests
clarinet test

# Check contract syntax
clarinet check
```

## 📊 Data Structures

### Jobs
- `job-id`: Unique identifier
- `employer`: Job creator
- `title`: Job title
- `description`: Job description
- `total-amount`: Total payment amount
- `milestones`: Number of milestones
- `contractor`: Assigned contractor (optional)
- `status`: Job status (open, in-progress, completed)
- `created-at`: Block height when created

### Milestones
- `milestone-id`: Unique identifier
- `job-id`: Associated job
- `description`: Milestone description
- `amount`: Payment amount
- `status`: Milestone status (pending, submitted, approved)
- `submitted-at`: Submission block height
- `approved-at`: Approval block height

## 🔐 Security Features

- ✅ Access control for job management
- ✅ Funds escrowed in contract
- ✅ State validation for all operations
- ✅ Automatic payment release on approval
- ✅ Duplicate application prevention

## 🎯 Future Enhancements

- 🔄 Dispute resolution mechanism
- ⏰ Deadline enforcement
- 📊 Contractor rating system
- 💼 Job category tags
- 📈 Performance analytics

## 📄 License

This project is licensed under the MIT License.
