# Aiken maintainer roles and responsibilities

This file details a lightweight model for Aiken's Maintainer Committee (MC) to share work, make decisions and maintain continuity. 

## Current committee

The working roster:

| Maintainer | GitHub | Current role |
| --- | --- | --- |
| Kasey White | [MicroProofs](https://github.com/MicroProofs) | Lead maintainer |
| Riley Kilgore | [Riley-Kilgore](https://github.com/Riley-Kilgore) | Maintainer/Backup |
| Matthias Benkort | [KtorZ](https://github.com/KtorZ) | Maintainer |


## Sharing the work

** Responsibilities:**

- **Lead maintainer:** Coordinate priorities, release readiness and security response; keep decisions moving; coordinate Board reporting*. Technical implementation and review remain shared work, not the lead's personal workload.
- **Backup:** One maintainer who agrees to cover coordination when the lead is unavailable. 
- **Whole committee:** Share code review, testing, documentation, issue triage and user/contributor support. Check for unanswered questions and stalled issues; assign an issue owner when follow-through needs one. No separate support, release or security job is required.

Maintainers should flag absences or capacity limits and hand over urgent work. This file promises neither fixed hours nor response-time guarantees, and makes no funding commitment.

*Coordinate quarterly Board reports under Article 29 and [PDR 6](https://github.com/pragma-org/PDRs/tree/main/PDR-0006-Project-Reporting). Use the existing [Aiken quarterlies directory](https://github.com/pragma-org/board/tree/main/Quarterlies/Aiken).

## Releases and security

Follow the current [contribution and release workflow](https://github.com/aiken-lang/aiken/blob/main/CONTRIBUTING.md#releasing). It requires maintainer-team access and uses automated release tooling. The lead coordinates readiness; an authorized maintainer executes the release and checks artifacts and notes.


**Confidential security contact:** Report suspected vulnerabilities directly to Lead and/or Backup. Do not direct vulnerability reports to public issues. Share sensitive details only with those needed to respond.

## Decisions and records

The [PRAGMA statutes](https://pragma.io/statutes/) allow committee self-organization within statutory limits (Article 26); regulations defining organization, responsibilities and authority require Administrative Board approval (Article 5.2). 

[PDR 8](https://github.com/pragma-org/PDRs/blob/main/PDR-0008-Maintainer-Committee/README.md) assigns the lead the initial documentation of committee organization, responsibilities and authority for Board approval. 

**How the Committee Makes Decisions**

1. Put the proposal, reasons and affected work in a discussion accessible to all committee members. Seek consensus and agree on a reasonable response deadline.
2. If a vote is needed, eligible voters are current committee members.
3. Quorum is participation by **at least half of eligible voters, rounded up**. Approval requires **yes votes to exceed no votes**. Nonresponses/Abstentions do not count as yes votes or reduce the number of yes votes required. 
4. In the event of a tie, the Lead casts the deciding vote.

These quorum, majority and tie break rules do not apply to removal votes. See Membership and continuity.

## Collaboration and expected behavior

Maintainers are expected to invite input before making decisions that affect the project, listen to differing views and explain their reasoning. Give specific feedback about the work, be open to criticism and use the committee’s decision process when you disagree.

The Maintainer Committee may address routine working issues directly (the committee can step in when collaboration breaks down without asking the Board to intervene). For example but not limited to, maintainers can clarify expectations, reset an unproductive discussion or ask an uninvolved maintainer to facilitate a conversation if everyone involved agrees.

Anyone may report a possible Code of Conduct violation directly to the Administrative Board under the [Incident Resolution Process](https://github.com/pragma-org/PDRs/blob/main/PDR-0010-Incident-Resolution/README.md). No one is required to try informal resolution first. Formal investigation and remedies under that process remain with the Board.

## Membership and continuity

### Membership voting process

1. **Propose:** 
    * New Members: Any current maintainer may nominate a willing contributor to join, or propose removing a maintainer, with brief reasons and a proposed effective date. A nomination should describe contributions and intended responsibilities.
    * A voluntary resignation needs no vote.
    * Any current maintainer may submit a proposal for maintainer review and vote.

2. **Notify and hear:** 
    * Admissions. Share the nomination and proposed responsibilities with all maintainers. Set a voting deadline and apply the ordinary quorum and voting rules in Decisions and records. The vote may close early if all eligible members have voted.
    * Removals. Give all maintainers and the person facing removal written notice of the proposal and the reasons for it. Allow at least 7 calendar days for discussion and response before voting begins. If the committee is eligible to decide under PDR 8, hold a recorded vote open for up to 3 calendar days. Announce both deadlines in advance. The vote may close early once the required number of final yes votes has been recorded. Closing the vote early does not shorten the appeal period.
Keep sensitive personnel and security information private. Handle conduct allegations through PDR 10.

3. **Eligibility.** Determine who can vote under [PDR 8](https://raw.githubusercontent.com/pragma-org/PDRs/refs/heads/main/PDR-0008-Maintainer-Committee/README.md). The person facing removal and anyone required to recuse are not eligible. If fewer than three members are eligible, refer the matter to the Administrative Board instead of holding a committee vote.

4. **Approval.** Removing the Lead requires a yes vote from every eligible member. Removing any other member requires yes votes from at least two thirds of all eligible members. Nonresponses do not count as yes votes or reduce the number of yes votes required. There is no casting vote.

5. **Implement and record:** Record the proposal, eligible-voter count, tally, decision and effective date. For admission, confirm acceptance, update the roster, name an onboarding contact and introduce review, release, security and reporting procedures. For removal and operating in accordance with [PDR 8](https://raw.githubusercontent.com/pragma-org/PDRs/refs/heads/main/PDR-0008-Maintainer-Committee/README.md), notify the member and the Board of the committee’s decision and when it will take effect. Tell the member how to appeal to the Board within 14 days of receiving notice. Arrange the handoff of open work and responsibilities for releases and security. The Board records the decision at its next meeting.
   - **During the appeal window:** The committee may remove any administrator rights as an interim measure under PDR 8. Coordinate with the authorized account owners, including the appropriate GA infrastructure contacts for GA-managed systems. This includes any administrative access: ie. code hosting, publishing, websites and DNS, communications and shared credentials.
   - **When removal takes effect:** If no appeal is filed, update the roster and coordinate revocation of any remaining access when the appeal period ends. If appealed, follow the Board’s decision.
