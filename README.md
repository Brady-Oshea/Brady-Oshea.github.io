# Portfolio starter

A one-page website in plain HTML and CSS. Open `index.html` in a browser to see it. No build step.

```
data-portfolio/
├── index.html                       page content
├── css/style.css                    colors and layout (variables at the top)
├── assets/
│   ├── placeholder-photo.svg        replace with your photo
│   ├── placeholder-screenshot.svg   replace with a screenshot of your final project
│   └── thumbs/placeholder.svg       replace with one image per project card
├── notebooks/                       exported notebook .html files
└── labs/                            write-ups, reports, PDFs
```

## Steps to make this your own

1. **Copy the repository.** On GitHub, click **Use this template**, or download the zip and upload the files to a new repository. (You can also fork this repo, too.)
2. **Fill in the text.** In `index.html`, replace everything in `[square brackets]`.
3. Optional: **Export notebooks.** Run the export cell at the end of a notebook. It downloads `_NOTEBOOK.html`. Rename it (for example `linear-regression.html`) and upload it to `notebooks/`. Put take-home write-ups in `labs/`.
4. **Link the cards.** Replace each `href="insert.link"` with a path, for example `href="notebooks/linear-regression.html"`. The HTML comment above each pair of links says which notebook and write-up go there. Write each card's description. Delete cards you do not need.
5. **Highlight project.** Add your final project to the top card: title, description, screenshot, and links. Leave the links as `insert.link` until it is finished.
6. **Images.** Add your own images to `assets/` and update each `src`. Give every image an `alt` description.
7. **Publish.** Repository **Settings → Pages → Deploy from a branch → `main`, `/ (root)` → Save.** The site appears at `https://<username>.github.io/<repository>/` after about a minute.

## Notes

- To change colors, edit the variables at the top of `css/style.css`. Defaults: Poly Green `#154734` for text accents and links; Mustang Gold `#BD8B13` only for the background shape.
- To remove the background shape, delete the `body::before` block in `css/style.css`.
- File → Print → Save as PDF gives a printable version.
