# Congressional Committee Membership and Agency Oversight Data

This project combines historical congressional committee membership from the [`unitedstates/congress-legislators`](https://github.com/unitedstates/congress-legislators) project with [Stewart and Woon’s congressional committee assignment data](https://web.mit.edu/cstewart/www/data/data_page.html). It also maps committee memberships to agency oversight relationships using Lewis and Selin’s [ACUS Sourcebook of United States Executive Agencies](https://www.vanderbilt.edu/csdi/sourcebook.php).

The data are organized in **long format**, preserving committee-specific memberships and positions rather than storing all of a member’s committees in a single string.

The principal outputs are:

- `data/members_committees_combined.rda`: one row per **member–Congress–chamber–committee**.
- `data/member_agency_oversight.rda`: one row per **member–Congress–chamber–agency**.

More detailed source records, crosswalks, and diagnostic files can be reproduced with the repository’s scripts.

## Workflow

1. Download historical committee membership YAML snapshots.
2. Combine snapshots and attach legislator and committee metadata.
3. Prepare Stewart and Woon’s committee assignments.
4. Harmonize committee names using explicit crosswalks.
5. Merge the two membership sources on member, Congress, chamber, and canonical committee ID.
6. Prepare ACUS reporting and appointment-confirmation committee relationships.
7. Attach canonical agency IDs.
8. Match congressional members to agencies through their committee memberships.

## Historical membership snapshots

### `download_committee_membership_versions.sh`

Downloads committed versions of:

```text
committee-membership-current.yaml
```

from the [`unitedstates/congress-legislators`](https://github.com/unitedstates/congress-legislators) repository.

The script uses `git log` to identify commits that modified the file and `git show` to export each version.

Run:

```bash
bash download_committee_membership_versions.sh
```

The output directory is:

```text
committee-membership-versions/
```

or, depending on local configuration:

```text
data/committee-membership-versions/
```

Each filename contains the commit date and short Git commit identifier, for example:

```text
committee-membership-2021-03-03-b9ef418.yaml
```

The commit date identifies when the repository snapshot was recorded. It should not automatically be interpreted as the effective date of every assignment in that snapshot.

### `combine_yaml.R`

Reads the saved YAML files and stacks committee membership observations across readable snapshots.

The script:

- Extracts snapshot dates from filenames.
- Infers Congress numbers from those dates.
- Reads committee membership records.
- Retains source filenames and paths.
- Combines valid snapshots.
- Skips files that cannot be parsed, including some snapshots with malformed YAML.

Run:

```r
source("combine_yaml.R")
```

or:

```bash
Rscript combine_yaml.R
```

The snapshot-level output is:

```text
data/membership_snapshots.rda
```

Important fields include:

- `snapshot_date`: Git commit date extracted from the filename.
- `congress`: Congress inferred from the snapshot date.
- `source_file` and `source_path`: source-file provenance.
- `thomas_id`: committee identifier from the YAML structure.
- `bioguide` or `bioguide_id`: member identifier, depending on the processing stage.
- Original membership fields, such as name, party, rank, or title, when available.

Repeated observations across snapshots are retained at this stage. They are not necessarily distinct assignment spells.

## United States membership data

### `code/make_members_committees.R`

Prepares the United States data in long format using the historical membership data, committee directory, and current and historical legislator metadata.

The script:

- Attaches committee names using `thomas_id`.
- Preserves original committee names, identifiers, membership titles, and available source metadata.
- Attaches legislator information using Bioguide IDs.
- Completes eligible missing ICPSR IDs using the [`legislators` R package](https://judgelord.github.io/legislators/).
- Resolves missing identifiers at the member–Congress level before joining them back to assignment records.
- Reports ambiguous identity matches rather than selecting arbitrarily among candidates.
- Retains unresolved member and committee records for review.

The output is:

```text
data/members_committees.rda
```

It contains the object `members_committees`, with one row per retained source membership record—not one row per member–Congress.

### Committee directory limitation

The current workflow uses `committees-current.yaml` to attach committee metadata. A current directory is not a historical committee-name crosswalk.

Historical committee IDs absent from that directory may represent historical parent committees or subcommittees. They are saved for review rather than automatically classified as subcommittees.

Congress-specific directories are needed when historically accurate names or committee classifications are required.

## Stewart and Woon membership data

### `code/make_stewart_woon_committees.R`

Prepares and corrects the Stewart and Woon assignment data.

The processed input used by the merge script is:

```text
data/committees_membership_103-115.rda
```

The source includes assignment-level information such as:

- ICPSR member ID.
- Congress and chamber.
- Detailed and abbreviated committee names.
- Committee-specific positions.
- Assignment and termination dates, where available.

The detailed `committeename` field is used for name harmonization. The abbreviated `committee` field is retained but is not treated as a unique committee identifier.

Stewart and Woon state:

> These data are made available for academic use, but may not be used commercially.

Users should consult the source documentation for the precise release, coverage, and applicable terms.

## Committee name crosswalks

Committee names differ across sources and over time. The project uses explicit crosswalks rather than substring matching or aggressive name truncation.

The main crosswalk files are:

```text
data/committee-crosswalk-unitedstates.csv
data/committee-crosswalk-stewart.csv
```

Important fields include:

- `committee_id`: project-defined, chamber-specific committee identifier.
- `committee_canonical`: readable harmonized committee name.
- `committee_scope`: House, Senate, Joint, or another entity scope.
- `committee_family`: broader grouping where defined.
- Original source committee name.
- Mapping method or review notes, where available.

For example, House and Senate Appropriations have distinct identifiers even though both have the canonical name `APPROPRIATIONS`.

Historical aliases may be grouped into longitudinal committee identities. These mappings are analytical choices; they do not imply unchanged jurisdiction or organizational continuity in every respect.

Abolished committees and separate select committees receive separate identifiers where appropriate. Leadership labels such as `SPEAKER`, and the label `NO COMMITTEE`, are not treated as committee memberships.

## Combined committee memberships

### `code/merge_committees.R`

The merge script:

- Reads the long-format source datasets and committee crosswalks.
- Removes specified incorrect United States member-identity pairs before merging.
- Quarantines unresolved member IDs, committee names, and member chambers.
- Checks for conflicting identifiers and duplicate join keys.
- Applies fully resolved committee corrections.
- Collapses repeated source observations within each member–Congress–chamber–committee.
- Performs a one-to-one full join on canonical membership keys.
- Retains source coverage and source-specific positions.

The join key is:

```r
c("icpsr", "congress", "chamber", "committee_id")
```

### Main output

```text
data/members_committees_combined.rda
```

The object `members_committees` has one row per **member–Congress–chamber–committee**.

Important variables include:

- `icpsr`: member ICPSR identifier.
- `bioguide`: Bioguide identifier, when available.
- `congress`: Congress number.
- `chamber`: member’s legislative chamber.
- `committee_id`: canonical committee identifier.
- `committee_canonical`: harmonized committee name.
- `positions_sw`: Stewart positions associated with that committee membership.
- `positions_unitedstates`: United States positions associated with that committee membership.
- `committee_names_sw` and `committee_names_unitedstates`: source names.
- `n_records_sw` and `n_records_unitedstates`: contributing source-record counts, when available.
- `in_stewart` and `in_unitedstates`: source-membership indicators.
- `source_coverage`: `both`, `stewart_only`, or `unitedstates_only`.
- `corrected_unitedstates`: indicator for memberships supplied or retained through the correction process.

Membership means **service at any point during the Congress**. This summary does not preserve separate assignment spells or establish that all reported positions were held simultaneously.

Source-specific positions are not automatically reconciled into a single authoritative role.

### Additional outputs

```text
data/members_committees_combined.csv
data/members_committees_combined_summary.rda
data/committee-memberships-aligned-detail.rda
```

The summary file contains a convenience member–Congress–chamber table with committee sets. Committee-specific role and date analyses should use the long-format or detailed assignment data.

### Corrections

Committee corrections are treated as replacements of the specified United States member–Congress–chamber committee set.

Correction names are standardized before application:

- Both semicolons and pipes delimit committee lists.
- Duplicate tokens are removed.
- Reviewed aliases are mapped explicitly.
- Ambiguous strings are not guessed.
- `0` is treated as unknown unless explicitly documented otherwise.
- Leadership labels are not interpreted as committee memberships.

If any token in a correction group remains unresolved, the entire replacement group is skipped and existing memberships are preserved.

### Discrepancies and coverage

The discrepancy report identifies committee memberships reported by only one source **within member–Congress–chamber groups represented in both sources**:

```text
data/discrepancies-between-stewart-and-unitedstates.csv
```

Both sources reporting some membership for a member does not mean they report the same individual committees.

A broader source-only coverage report is also saved:

```text
data/committee-memberships-source-only.csv
```

Differences may reflect errors, incomplete coverage, observation timing, unresolved mappings, or differing source definitions.

## ACUS agency oversight relationships

The ACUS workflow begins with the source workbook, converts it to CSV, and preserves a raw version:

```text
data/ACUS-sourcebook.xlsx
data/ACUS-raw.csv
data/ACUS.csv
```

Reviewed source corrections are applied centrally to `ACUS.csv` and recorded in:

```text
data/ACUS-source-correction-audit.csv
```

Downstream scripts read the same corrected CSV.

### Committee relationships

The project processes two ACUS fields:

- `Reporting Committees`: committees to which agencies report.
- `Committeesconfirmingapps`: committees considering appointment confirmations.

**`Committeesconfirmingapps` concerns appointments, not appropriations.** A committee’s consideration of an appointment is also distinct from the Senate’s final confirmation decision.

The ACUS mapping script:

- Splits multi-committee fields without splitting commas within names.
- Handles House and Senate prefixes.
- Preserves parenthetical appointment and referral notes.
- Maps names to canonical committee IDs.
- Assumes Senate scope for unprefixed appointment-confirmation committee names.
- Saves unresolved mappings and field-level completeness diagnostics.

Outputs include:

```text
data/committee-crosswalk-acus-reporting.csv
data/committee-crosswalk-acus-confirmation.csv
data/acus-reporting-committee-lookup.csv
data/acus-confirmation-committee-lookup.csv
data/acus-committee-relationships.rda
```

The relationship file retains detailed tokens, notes, mapping status, and agency-level committee links.

## Canonical agency identifiers

### `code/make_oversight_committee_data.R`

Agency names are matched to the master agency crosswalk to obtain:

```text
department_agency_acronym
```

This is the canonical agency identifier used in the final oversight data.

Multiple ACUS names may map to the same canonical agency. A single ACUS name must not map to conflicting canonical IDs.

The prepared agency data are saved as:

```text
data/oversight_committee_data.rda
```

Unmatched agency names and a local copy of the agency crosswalk are also saved for review and reproducibility.

## Member–agency oversight data

Congressional members are linked to agencies through their committee memberships and the mapped ACUS relationships.

The final output is:

```text
data/member_agency_oversight.rda
data/member_agency_oversight.csv
```

The object `member_agency_oversight` has one row per:

```r
c("icpsr", "congress", "chamber", "department_agency_acronym")
```

Important variables include:

- `has_reporting_relationship`: at least one mapped reporting-committee relationship.
- `has_approving_relationship`: at least one mapped appointment-confirmation committee relationship.
- `reporting_committee_position`: observed position labels across relevant reporting committees and sources.
- `approving_committee_position`: observed position labels across relevant confirmation committees and sources.
- Source-specific reporting and approving position fields.
- Reporting and approving committee IDs and names.
- Counts of relevant reporting and approving committees.
- Source-membership indicators.
- Position-disagreement and partial-mapping indicators.
- `agency_relationship_time_assumed`: indicates assumed temporal applicability of ACUS relationships.

Missing position labels remain missing; they are not interpreted as ordinary member service.

The detailed intermediate output is:

```text
data/member_agency_oversight_detail.rda
```

It preserves committee-specific membership, position, relationship, and coverage information.

### Interpretation and temporal limitations

The ACUS relationships used here are not Congress-specific. The current workflow applies them to Congresses represented in the membership data as an **explicit analytical assumption**, not as verification that every agency–committee relationship existed in every Congress.

The data therefore identify mapped institutional oversight relationships, not necessarily:

- Actual oversight activity by a member.
- Participation in a hearing.
- A member’s confirmation vote.
- Simultaneous membership and agency jurisdiction within a Congress.
- Historically verified agency jurisdiction for every Congress.

The final table contains member–agency combinations with at least one mapped relationship. It is **not a complete member-by-agency panel with verified zeros**.

Users requiring historical jurisdiction should construct dated or Congress-specific agency–committee relationships before interpreting the links as oversight in that period.

## Citation

Because the membership data combine multiple sources, cite this project and the underlying membership sources. For agency oversight analyses, also cite Lewis and Selin.

Suggested project citation:

> Devin Judge-Lord. 2026. “Congressional Committee Assignments, Leadership Positions, and Agency Oversight Relationships.”

Report the release or repository commit used and the actual Congress coverage of that version.

Underlying sources:

- Charles Stewart III and Jonathan Woon. *Congressional Committee Assignments*. Cite the specific release used.
- The United States project. *Unitedstates/Congress-Legislators*. Cite the repository and relevant version or access date.
- David E. Lewis and Jennifer L. Selin. 2012. *ACUS Sourcebook of United States Executive Agencies*. Administrative Conference of the United States.

If using additional variables from Voteview or other datasets, cite those sources as well.

## References

Devin Judge-Lord, Eleanor Neff Powell, and Justin Grimmer. 2025. “The Effects of Shifting Priorities and Capacity on Elected Officials’ Policy Work and Constituency Service: Evidence from a Census of Legislator Requests to U.S. Federal Agencies, Replication Data.” *American Journal of Political Science*. Harvard Dataverse. [Replication data](https://doi.org/10.7910/DVN/LWOCW).

Lewis, David E., and Jennifer L. Selin. 2012. *ACUS Sourcebook of United States Executive Agencies*. Administrative Conference of the United States. [Sourcebook information](https://www.vanderbilt.edu/csdi/sourcebook.php).

Stewart, Charles III, and Jonathan Woon. *Congressional Committee Assignments*. [Source data and release documentation](https://web.mit.edu/cstewart/www/data/data_page.html).

The United States project. *Unitedstates/Congress-Legislators*. [GitHub repository](https://github.com/unitedstates/congress-legislators).

Lewis, Jeffrey B., Keith Poole, Howard Rosenthal, Adam Boche, Aaron Rudkin, and Luke Sonnet. *Voteview: Congressional Roll-Call Votes Database*. [Voteview](https://voteview.com). Cite the version or access date used when incorporating Voteview data.
