# Data

Patient-level study data is **not** included in this public repository.

To run the pipeline locally, place your Excel file here as `raw_dataset.xlsx`:

```bash
cp "/path/to/your-dataset.XLS" data/raw_dataset.xlsx
```

The original study file may use a `.XLS` extension but is typically Excel 2007+ format. Renaming/copying to `.xlsx` is required for `readxl` to read it correctly.

Update the path in `config.yml` if you use a different filename or location.
