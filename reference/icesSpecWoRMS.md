# ICES Species (WoRMS) code list snapshot

A dataset containing a copy of the ICES 'Species (WoRMS)' code list. The
latest code list can be downloaded from https://vocab.ices.dk/.

## Usage

``` r
icesSpecWoRMS
```

## Format

A data frame with the following columns:

- CodeTypeGUID:

  GUID of the code type in ICES Vocabulary (e.g. the 'Species (WoRMS)'
  list).

- CodeTypeID:

  Numeric ID of the code type.

- Guid:

  GUID identifying this code record.

- Id:

  Numeric ID of this code record.

- Key:

  AphiaID (numeric key from WoRMS).

- Description:

  Scientific name.

- LongDescription:

  (If present) additional description; often not used.

- Modified:

  Datetime the record was last modified at ICES.

- Deprecated:

  Logical; whether this code is deprecated at ICES.

- DateDownloaded:

  Date the snapshot was downloaded, e.g. "2023-10-18".

## Source

<https://vocab.ices.dk/>
