---
title: Privacy policy
description: How the hledger-flow command-line application handles your files and checks for releases.
---

## Statement files

You download your statements and place them in your ledger directory.
hledger-flow runs hledger on your computer to turn those files into plain-text
accounting journals and reports. It uses ordinary files, has no database, and
does not upload your statements, journals, or reports.

You can inspect, move, or delete these files yourself. Generated journals,
reports, preprocessed statements, and files kept for recovery can still
contain transactions after you delete an original statement.
See [generated files and recovery](/reference/input-files/#generated-files-and-recovery).

## User scripts

If you add a `preprocess` or `construct` script to an account, hledger-flow
runs it with your permissions and passes it the input file path and the bank,
account, and owner names. The script can read files, write copies, or send data
over the network, depending on its code.

## Release checks

Interactive `import` and `report` commands can contact GitHub to check for a
new release. Homebrew installations can also check the formula on GitHub.
GitHub receives the requester's IP address and the user agent `hledger-flow`.
The requests contain no statement contents, account names, or file paths from
your ledger. Set `HLEDGER_FLOW_NO_UPDATE_CHECK=1` to disable these checks.
See [release notices](/reference/release-notices/).
