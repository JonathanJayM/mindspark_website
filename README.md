# MindSpark Chess & Scrabble Club — Website

The official website of MindSpark Chess & Scrabble Club: seven static HTML
pages explaining the club's chess and Scrabble programmes, events, impact and
how to get involved.

## Pages

| File | Purpose |
|---|---|
| `index.html` | Home — hero, programme highlights, latest events |
| `about.html` | Who we are, vision, mission, team |
| `programmes.html` | Chess and Scrabble programmes |
| `events.html` | Upcoming events and past competitions |
| `impact-gallery.html` | Impact figures and photo gallery |
| `get-involved.html` | Join, partner, support |
| `contact.html` | Contact details and enquiry form |

Plain HTML/CSS/JS — no build step. Open any page in a browser, or serve the
folder with any static file server.

## Search

Every page has a magnifier button in the menu bar (or press `/`). The search
lives entirely in `js/search.js`: on a visitor's first search it fetches each
page listed in `PAGES` at the top of that file, strips the HTML to plain text,
and matches the query against it. Results appear in a popup with a snippet;
nothing is sent to any server. If a new page is added to the site, add it to
the `PAGES` list in `js/search.js` so it becomes searchable.

## Contact forms

The enquiry forms on `contact.html` and `get-involved.html` send email via
[FormSubmit](https://formsubmit.co) to `mindsparkchessacademy@gmail.com`.
Submission is handled by `js/main.js` (section 9), which posts the form with
`fetch` and shows the styled success/error note.

- **First-time activation:** submit the contact form once — FormSubmit emails
  an activation link to the club address. Click it once; the form then works
  permanently.
- **Spam protection:** each form has a hidden `_honey` honeypot field that bots
  fill but humans never see. reCAPTCHA is disabled (`_captcha=false`) to keep
  the form friction-free; add it back if spam ever becomes a problem.

## Image credits

Stock photographs are used as temporary stand-ins for the club's own photos.
See `ATTRIBUTION.md` for sources and licences. Team headshots are placeholders
until approved photos are available.

## Deployment

Intended for GitHub Pages: enable it in **Settings → Pages** with source
"Deploy from a branch", branch `main`, folder `/ (root)`.
