Source code for: http://kuniga.me/

# Operational

## Details

* `_layout` includes the definition of templates. A template can customize the HTML structure and things like including JavaScript libraries.

## Building

* Get repo

    git clone git@github.com:kunigami/kunigami.github.io.git

Setup:

    git config --local core.hooksPath .githooks/

### MacOS

* Upgrade ruby. the MacOS version is outdated:

`brew install ruby`

* Use brew's version:

`echo 'export PATH="/usr/local/opt/ruby/bin:$PATH"' >> ~/.bash_profile`

* Install dependencies:

`bundle install`

### Linux (Ubuntu)

* Get ruby dev:

`apt install ruby-dev`

* Install dependencies:

`bundle install`

## Run

* Run website on localhost

`bundle exec jekyll serve`

* Open `https://localhost:4000` in the browser

## References

* https://jekyllrb.com/docs/installation/macos/


# Architecture

## Blog

The blog uses Jekyll's structure.

Posts:

* Located under `blog/_posts`
* File named `YYYY-MM-DD-short-name.md`


## Other pages

`/docs/` are setup by

* Listing `.md` pages under `docs_/`
* Registering in `_config.yml`:

```
collections:
  docs:
    output: true
```

Same for `/amuseum/`.

## Plugins

* RSS Feed: `jekyll-feed`

## Mermaid diagrams

Enable Mermaid in a post or page's YAML front matter:

```yaml
mermaid: true
```

Then use a fenced `mermaid` block:

````markdown
```mermaid
flowchart LR
    accTitle: Example control-flow graph
    A --> B
    B --> C
    B --> D
    D --> A
```
````

The shared layout loads Mermaid only for pages with `mermaid: true`. Diagrams
render in the browser using Mermaid 12.4.1 from jsDelivr; no Jekyll plugin is
needed. `<pre class="mermaid">` blocks are also supported. With JavaScript
disabled, a failed library download, or an invalid diagram, the source stays
visible. Add `accTitle` and `accDescr` to diagrams for accessible descriptions.

The default node color is `#8FA8E8`, with dark text and opaque white edge-label
backgrounds. Change `themeVariables.primaryColor` in `js/mermaid.js` to customize
the default color across diagrams.
Diagram text uses `themeVariables.fontSize: '14px'`. Flowcharts use
`flowchart.padding: 8` and `flowchart.minNodeWidth: 0` so boxes fit their labels.

## Expandable images

Use this include in a post with separate thumbnail and full-size image filenames.
Both are resolved under `resources_path`, defined by `{% include blog_vars.html %}`
as `{{ site.url }}/resources/blog/{{ page.vanity }}`:

```liquid
{% include image-modal.html
   thumbnail="thumbnail.png"
   full="full.png"
   alt="Description of the image"
   caption="Optional caption" %}
```

The thumbnail links to the original image without JavaScript. With JavaScript, it
opens a keyboard-accessible modal. Close with Escape, the × button, or a click
outside the dialog. The full-resolution image fits within the viewport; use
“Open image in new tab” for the browser's native image view in a new tab. The full image loads
only when opened. Multiple includes can share a page.
