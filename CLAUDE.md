# CLAUDE.md

Interactive pharmacology teaching simulations, published as a GitHub Pages (Jekyll) site. Students reach every simulation from `index.html`.

## Rules

### 1. One self-contained HTML file per simulation
- Each simulation is a single `.html` file at the repo root. All CSS goes in one `<style>` block and all JS in `<script>` blocks in that file.
- Use no external CSS or JS, no CDNs, no frameworks, no build step, no separate asset files. Draw charts with `<canvas>` or inline SVG.
- The file must work offline when someone opens it straight from disk.
- Links out to references (PubMed, DOI, etc.) are fine.

### 2. Keep the layout clean and uncluttered
- Show one main idea per view. Avoid dashboards crammed with panels.
- Show controls (sliders, toggles) only when they are needed. For example, the PK files reveal `.controls-panel` only on the steps that use it.
- Use plenty of whitespace and a limited palette: one accent colour per simulation, plus neutral greys.
- Keep text short and student-facing. Put equations in `.equation-box`.
- Make it responsive: the layout must stack to one column below about 900px.

### 3. Match the existing PK files
Use `First_Order_Elimination_Kinetics_Revision.html` and `First_vs_Zero_Order_Elimination_Kinetics_Revision.html` as the style reference. Copy their structure rather than inventing a new one:
- **CSS variables:** `--bg #f8fafc`, `--card-bg #fff`, `--text-main #1e293b`, `--text-muted #475569`, `--border #e2e8f0`, plus the accent colours (`--accent`, `--secondary`, `--danger`, and others).
- **Font:** the system font stack (`-apple-system, BlinkMacSystemFont, "Segoe UI", Roboto, …`), with `line-height: 1.65`.
- **Top nav:** a dark `.top-nav` bar (`#0f172a`) with a `.return-btn` that links to `index.html`. Every simulation must have this link.
- **Header:** dark gradient (`#0f172a` to a topic colour), centred `h1` at about 2.3rem, and a muted subtitle.
- **Body:**
  - For scrollytelling pages: a two-column `.scrolly-container` with `.narrative-col` `.step` cards on the left and a sticky `.visual-col` card on the right. Steps are activated with `IntersectionObserver`.
  - For other pages: the same card styling (white, 1px `--border`, 10–12px radius, soft shadow).
- **Visual panel:** `.metrics-bar` / `.metric-card` readouts using tabular numbers, and a canvas chart.
- **Footer:** the same disclaimer footer as the PK files.
- Give each new simulation its own header gradient and accent colour. Keep everything else consistent.

### 4. Always update `index.html` when adding a simulation
`index.html` lists every root `.html` file automatically through Jekyll, but it gets titles and grouping from the filename. For every new simulation:
1. Name the file in `Title_Case_With_Underscores.html`. The index turns underscores into spaces to make the displayed title.
2. Check that the filename matches the right topic regex in the `groups` array. Extend the regex if it doesn't, so the file isn't left under "Other simulations".
3. If the title that is generated automatically reads badly, add an entry to the `aliases` map.
4. Mention the `index.html` change in the commit.

## Workflow
- To test, open the file directly in a browser. There is nothing to build.
- Use New Zealand / UK English in student-facing text (`lang="en-NZ"` is acceptable).
