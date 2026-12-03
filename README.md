# Stephen Czekalski: portfolio

A small Hugo site (v0.147.7, the version your current site uses). No theme, no JavaScript, no dependencies.

## Run it

    hugo server        # live preview at http://localhost:1313
    hugo --gc --minify # production build into ./public

## Where things live

| To change...                  | Edit                                                    |
| ----------------------------- | ------------------------------------------------------- |
| Name, links, email, resume    | `hugo.toml` (`[params]`)                                |
| Intro text and "at a glance"  | `content/_index.md`                                     |
| "What I'd bring" points      | `data/strengths.yaml`                                   |
| Work experience               | `data/experience.yaml`                                  |
| Skills and their proof links  | `data/skills.yaml`                                      |
| Education / certifications    | `data/education.yaml`, `data/certifications.yaml`       |
| A project                     | `content/projects/*.md`                                 |
| Colors and type               | top of `assets/css/main.css`                            |

Add a project: copy a file in `content/projects/` and give it a `weight` to set its place in the list. Each project gets its own page. Use `repo` and `repoLabel` for one source link, or a `repos` list of `label` and `url` pairs when there is more than one. A card can also link straight to GitHub without a page: leave out `caseStudy: true` and add `build: render: never`.

Optional extras: drop `portrait.webp` in `static/images/` to show a photo in the sidebar, and a PDF in `static/` plus `resume = "/file.pdf"` in `hugo.toml` to show a resume link.

## Deploy

`.github/workflows/deploy.yml` builds and publishes to GitHub Pages on every push to `main`. In the repo settings, set Pages source to "GitHub Actions". If you host your custom domain elsewhere, upload the contents of `public/` instead.
