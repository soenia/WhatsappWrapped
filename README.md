# WhatsApp Group Chat Wrapped

Create a summary of your WhatsApp group chat locally using R.
Supports German and English exports.
As far as I know, it works with Apple exports only.

## Features

- Message activity over time
- Emoji statistics
- New group members
- Voice chat and media analysis
- Shared locations and polls statistics
- Two-page HTML & PDF posters

## How to use

1. Clone the repository in your terminal:

```sh
git clone https://github.com/soenia/WhatsappWrapped.git
cd WhatsappWrapped
```

2. Open `whatsapp-wrapped.Rproj` in RStudio.
3. Export your WhatsApp chat (without media) and save it locally in the project folder (not committed!).
4. Run the analysis and follow the console prompts:

```r
source("R/load.R", encoding = "UTF-8")
result <- run_wrapped("my_chat.txt")
```

Missing R packages are installed automatically (requires internet access).

You will be asked to enter some information about the statistics you want to generate (like the start date) in the console.
Alternatively, you can provide the parameters directly in the function call:

```r
result <- run_wrapped(
  input_file = "my_chat.txt",
  group_name = "Our group",          # Group name displayed on the poster
  owner_name = NULL,                 # Optional: person who exported the chat
  group_created_date = NULL,         # Inferred from group events, or set explicitly
  start_date = "2026-01-01",
  end_date = "2026-12-31",
  language = "en",                   # poster language (en/de); English by default
  date_order = "dmy",                # date format used in the chat export (dmy/mdy/ymd)
  people = c("Full contact name" = "Nickname"), # rename participants for the poster
  ask = FALSE,                       # disable console prompts
  download_assets = TRUE,            # download emojis and map tiles (requires internet connection)
  map_provider = "auto",
  output_file = "output/my_wrapped.pdf"
)
```

If an error occurs, you might consider changing the `date_order` parameter (dmy/mdy/ymd) to match your chat export format.

The default output is `output/wrapped.html`; `output_file` selects another path.
To convert an existing HTML poster to PDF, use:

```r
export_poster_pdf("output/wrapped.html")
```
More options: (a detailed guide will follow MAYBE)

## Privacy

This project never uploads your chat. It processes your chat entirely locally.  
Do NOT commit real chat exports, statistics or posters to GitHub.

This project is for private use only.
Ask your group members before analysing their messages.
Keep the results private and get their explicit agreement before sharing any statistics or posters.

**NEVER EVER upload your group chat to any websites or AI tools.**
This is NOT OKAY (and probably illegal?).
It contains other people's personal data. Respect their privacy!!

Emoji and map images are downloaded by default.
Image providers receive your IP address and the requested emoji IDs or map tile coordinates, but no chat text or participant names.
Use `download_assets = FALSE` to disable these requests (requires cached emojis; missing maps use a coordinate grid).
