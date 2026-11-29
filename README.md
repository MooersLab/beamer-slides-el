![Version](https://img.shields.io/static/v1?label=beamer-slides-el&message=0.1.1&color=brightcolor)
[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](https://opensource.org/licenses/MIT)
# Library of Elisp functions for creating Beamer slides inside Emacs

This library provides custom functions to speed up slide-by-slide assembly of Beamer presentations for scientific talks.
Unlike in some fields, scientific talks are image-heavy and text-light.
Think of each slide as a billboard that communicates one idea.
The title of the slide is provided to be more precise about the take-home message of the content of the slide

Beamer is a LaTeX package that supports assembling slideshows and creating posters.
You are prompted to add the slide title, which also serves as the section title.
The mouse cursor lands in the notes section, prompting you to record slide metadata.
Some functions wrap the slide around an Org-mode list (which will be converted to LaTeX) or a figure name to automate assembling list and image slides.
These functions replace reusing existing slides as templates.


# Why still make slides by hand in the Age of AI?

I realize that many people use AI to assemble their slides.
If your audience can tell your slides were made by AI because you're not yet a master of deception with AI, they will know you didn't put much effort into your slideshow and probably did not think deeply about it.
They will feel cheated and upset that maybe somebody else who was more deserving should have filled your slot in the speaker lineup.

# How to use AI responsibly in slide assembly

AI might help you get over a mental block when assembling your slides, but you'll end up spending more time reworking AI-suggested slides than building them from scratch.

Instead, these are more productive ways of using AI to prepare a slide show:

- Use AI as a muse for suggestions on what content to include.
- Use AI to make plots and tables.
- Use AI to suggest the take-home message of the slide to go in the title.
- Use AI to provide an audience member's perspective on your slides in order to identify gaps in clarity, content, logic, and flow.
- Ask AI how you can replace text-heavy slides with images. The goal in scientific talks is to eliminate as many text-heavy slides as possible. It is better to show the items in a list with images than words. A text-light slideshow discourages the temptation to read from your slides.
- Dictate the content of each note section of each slide. AI will transcribe your dictations. I usually memorize my talks and never refer to the notes, but generating these notes is part of figuring out what I want to say.


## Features:

- Converting org-mode elements like dash lists and tables to Beamer format
- Creating specialized slides (title, acknowledgments, equations, code blocks, etc.)
- Working with multimedia elements like images and videos
- Supporting two-column layouts

## Installation with use-package and straight
Add this to your `init.el` file and reload Emacs or evaluate it in the scratch buffer.
Straight will `git clone` this repo and store it in the `repos` subfolder of your `.emacs.d` folder.
```elisp
(use-package beamer-slides
  :straight
  '(:type git
    :repo "https://github.com/MooersLab/beamer-slides-el.git"
    :files ("mooerslab.el")))
```
The functions will always be available.

## Usage
If you have the package **vertico** installed, enter `M-x beamer-slides-` to see a list of functions in the minibuffer.
If you have installed the **marginalia** package, you will also see the first line of the document string describing what the function does.
Press `C-n` repeatedly to navigate down to the function you want to select and execute.

## Alternate approach of loading the package
Add this function to your `init.el` file to load the file of home-made functions manually.
Edit the file path to customize for your system:
```elisp
;;;## beamer-slides-load
;; Inspired by https://sachachua.com/dotemacs/index.html#org4dd39d0
(defun beamer-slides-load ()
  "Load beamer-slides.el file."
  (interactive)
  (let ((file-path "~/6112MooersLabGitHubLabRepos/beamer-slides/beamer-slides.el"))
    (if (file-exists-p (expand-file-name file-path))
        (load-file file-path)
      (message "Cannot find beamer-slides.el file"))))
```
Enter `M-x beamer-slides-load` to load the functions.

## Available Functions

| Function | Description |
|----------|-------------|
| `beamer-slides-dash-to-bullet-list-slide` | Convert an org-mode dash list to a complete beamer slide with section |
| `beamer-slides-wrap-image-prefix` | Wrap the image filename prefix in the current region with a beamer figure slide |
| `beamer-slides-org-table-to-beamer-slide` | Convert an org-mode table to a LaTeX table in a beamer slide |
| `beamer-slides-acknowledgements-slide` | Insert a beamer slide for acknowledgments with the standard format |
| `beamer-slides-title-slide` | Insert a beamer title slide with the standard format |
| `beamer-slides-code-block-slide` | Insert a beamer slide with a code block using the standard format |
| `beamer-slides-beamer-aligned-equations-slide` | Insert a beamer slide with aligned equations using the standard format |
| `beamer-slides-beamer-video-slide` | Insert a beamer slide with a video element using the standard format |
| `beamer-slides-beamer-two-columns-dashed-lists-slide` | Convert two org-mode dashed lists to a two-column beamer slide |

## Status
Passed 14 unit tests.

## Update history
|Version      | Changes                                                                                                                                  | Date                |
|:------------|:-----------------------------------------------------------------------------------------------------------------------------------------|:--------------------|
| Version 0.1 |   Added badges, funding, and update table. Initial commit.                                                                              | 2025 August 20   |
| Version 0.1.1 |   Updated the text with a warning about using AI to make slides.                                                                      | 2026 November 29   |

## Sources of funding
- NIH: R01 CA242845
- NIH: R01 AI088011
- NIH: P30 CA225520 (PI: R. Mannel)
- NIH: P20 GM103640 and P30 GM145423 (PI: A. West)




