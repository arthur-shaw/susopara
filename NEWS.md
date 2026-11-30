# susopara 0.0.0.9002

- Parses GPS [source](https://docs.mysurvey.solutions/headquarters/export/paradata_file_format/#osource) and [mode](https://docs.mysurvey.solutions/headquarters/export/paradata_file_format/#omode) fields introduced in SuSo version 26.09, adding `gps_source` and `gps_mode` columns, whether or not GPS provider details are present in paradata.

# susopara 0.0.0.9001

- Add function to find paradata (`find_paradata()`)
- Improved `read_paradata()` to ingest and combine one or more paradata files
- Migrated for handling SuSo questionnaire metadata to their own package: [susometa](https://github.com/lsms-worldbank/susometa)

# susopara 0.0.0.9000

- Initial release
