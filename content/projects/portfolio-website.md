---
title: "My previous portfolio site"
summary: "The portfolio site I built before this one, using Gatsby and React. Project pages are written in Markdown, and the project list comes from a JSON file."
stack: ["JavaScript", "React", "Gatsby", "GraphQL", "Sass"]
repo: "https://github.com/stephencz/portfolio-website"
caseStudy: true
weight: 11
---

## Overview

Before this site, I had another one, built with Gatsby. Gatsby is a static site generator that uses React. The site lists projects, and each project gets its own page. This site took its place.

## How it was built

The content and the code are kept apart. Each project's description is a Markdown file, and the details, such as its name, links and image, live in one JSON file. When the site is built, Gatsby reads both using GraphQL queries and generates a page for every project. To add a project, I add an entry to the JSON and a Markdown file. The styling is Bootstrap with Sass.

The homepage has a drawing of a computer monitor with scrolling lines of pretend code. It is built from plain HTML elements and animated with CSS, so there is no image behind it.

## What replaced it

This site is built with Hugo instead. It has no JavaScript, and it builds in a fraction of a second.
