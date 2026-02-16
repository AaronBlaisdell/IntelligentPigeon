# Pacme

Pacme is a Pacman-style browser game where:

- You control Pacme using arrow keys or WASD.
- The Pacme avatar is generated from an uploaded face photo.
- Each ghost can also use uploaded/cropped face photos (friends, family, etc.).

## If you're brand new to GitHub (no coding experience)

This section is a click-by-click guide.

### What words mean (plain English)

- **Repository (repo)** = your project folder on GitHub.
- **Root / top level** = the first page of files you see when you open the repo.
- **GitHub Pages** = GitHub's feature that turns your repo into a website link.

### Goal

Make this link open your game:

- `https://<your-username>.github.io/<repo-name>/`

---

## Step-by-step: publish Pacme to GitHub Pages (click only)

### 1) Open your repository

1. Go to [github.com](https://github.com) and sign in.
2. Click your repository (example: `pacme-game`).
3. Click the **Code** tab.

### 2) Confirm the files exist

At the top level file list, make sure you can see:

- `index.html`
- `pacme/` (folder)

Inside `pacme/`, make sure you see:

- `index.html`
- `script.js`
- `styles.css`

> This repo is designed so root `index.html` sends visitors into `./pacme/` automatically.

### 3) Turn on GitHub Pages

1. In the same repo, click **Settings**.
2. In the left menu, click **Pages**.
3. Under **Build and deployment**:
   - Source: **Deploy from a branch**
   - Branch: **main**
   - Folder: **/(root)**
4. Click **Save** (if Save is grayed out, that's okay—settings are already correct).

### 4) Open your live site

1. Stay on **Settings → Pages**.
2. Wait for the message: **“Your site is live at …”**
3. Click that exact link.

Use this format as a quick check:

- `https://<your-username>.github.io/<repo-name>/`

### 5) If you still get 404

Do these in order:

1. Wait 2–5 minutes (first deployment can be delayed).
2. Hard refresh your browser tab (`Ctrl+Shift+R` on Windows, `Cmd+Shift+R` on Mac).
3. Confirm you opened the exact repo (not an older similarly named repo).
4. Re-open **Settings → Pages** and click the exact live URL shown there.
5. Check repository visibility is **Public**.

---

## Run locally

From the repository root:

```bash
python3 -m http.server 8000
```

Then open: <http://localhost:8000/pacme/>

## Avatar flow

1. Upload a photo for Pacme (or any ghost slot).
2. Use zoom and horizontal/vertical sliders to frame the face.
3. Click **Save avatar**.
4. Start/restart the game to play with your custom avatars.

## GitHub Pages deployment

If you publish this repository with GitHub Pages from the repository root, use your site URL as:

- `https://<username>.github.io/<repo-name>/`

The root `index.html` file redirects to `./pacme/`, so the game opens correctly even when the repository name changes.
