# Volunteer degree-planning pilot

Status: proposal only. Nothing below is implemented, and this document makes no promise about privacy, security, accuracy, or service availability.

## Idea

Offer free, opt-in degree-planning help to volunteers recruited through Discord. A volunteer could privately provide the minimum information needed to discuss a plan, receive an unofficial planning result, and choose whether to help test future tooling. The initial pilot would focus on Foothill College. If the process proves workable, coverage could expand gradually to additional schools rather than assuming one catalog or audit format fits all institutions.

## Consent and data handling

The intake should be private rather than posted in a public Discord channel. Consent for the planning service should be separate from consent to use a record as a test fixture; accepting one must not imply the other. The proposed process should collect only what the selected planning task needs, explain what will be retained and why, provide a deletion path, and delete material when it is no longer needed or when the volunteer asks, subject to any clearly disclosed operational limits.

Raw volunteer records should never be committed to this repository or treated as available for model training. Any fixture used for development should instead be fictional or carefully de-identified. De-identification is not a guarantee: unusual course histories, dates, combinations of facts, or other context can create reidentification risk. Fixtures should therefore be reviewed as potentially sensitive and kept separate from raw intake.

## Roles and channels

Discord could be the recruitment and human-support channel, not an assumption that a Discord identity is an authenticated institution or student record. An authenticated MCP integration, if one is later provided, could have separately defined roles and permissions for submitting data, requesting a plan, or administering a service. Discord participants and MCP callers should not automatically receive the same access, and the proposal should not imply that either channel proves identity or authorization beyond what it actually establishes.

## Accuracy and scope

Results would be unofficial planning assistance, not degree audits, enrollment advice, transfer-credit rulings, or institutional determinations. The service should disclose source dates, assumptions, missing information, and uncertainty, and direct volunteers to confirm requirements with Foothill (and later each participating school). A Foothill-first pilot can expose school-specific limits before broader coverage is attempted; multi-school support should be added incrementally with school-specific sources and review rather than presented as universal accuracy.

## Open questions

Before implementation, define the private intake workflow, consent language, retention and deletion procedure, fixture review process, Discord/MCP authorization boundaries, escalation path for sensitive requests, and the minimum evidence needed to label a result unofficial and useful.
