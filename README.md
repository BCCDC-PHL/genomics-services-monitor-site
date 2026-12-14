# BCCDC-PHL Genomics Services Monitor Site

This site is used to monitor the state of genomics services.

## Development Setup

This site is written in [ClojureScript](https://clojurescript.org/), a dialect of [Clojure](https://clojure.org/) that compiles down to JavaScript.  

### Prerequisites - JDK, Clojure & NPM
The ClojureScript compiler requires JDK 8 or later. Follow [this guide](https://clojure.org/guides/getting_started) to installing clojure on your platform before starting development on this site.

The 'Node Package Manager' ([NPM](https://www.npmjs.com/)) is required for installing JavaScript dependencies. Follow [this guide](https://docs.npmjs.com/downloading-and-installing-node-js-and-npm) to install NPM on your platform.

After cloning this repository, run `npm install` from the top-level of the repo to install the JavaScript dependencies into the `node_modules` directory.

### Seed Data
The site reads its data from `resources/public/data`, which isn't checked in. To fill it with mock services and logs for development, run (with [babashka](https://babashka.org/) installed):

```
npm run dev:data
```

This writes `config.json`, a services file per account, a log per service and 24 hours of resource usage history per service and for the host, then keeps them up to date every 10 seconds the way the real collector does (timestamps are relative to now, so data written once turns stale after 5 minutes). Run `bb scripts/generate-dev-data.clj` to write the data once, or add `--errors` to include files that fail to load.

### Demo
There's a public demo of the site on GitHub Pages, published from `main` by [.github/workflows/pages.yml](.github/workflows/pages.yml). It's the same app built with demo mode on (the `:demo` build in `shadow-cljs.edn`): instead of fetching the collector's files, it generates the same made-up data as the seed data script (`genomics-services-monitor.demo-data`) in the browser, and moves it on every 10 seconds like the collector, so it's always current. To build it locally:

```
npm run build:demo
```

This writes the site to `target/demo`, ready to serve as static files, e.g. with `python3 -m http.server -d target/demo`. For GitHub Pages to publish it, set the repository's Settings > Pages > Source to "GitHub Actions".

### Emacs - CIDER
[CIDER](https://cider.mx/) is a clojure(script) development environment for [Emacs](https://www.gnu.org/software/emacs/). To install CIDER, first add the [MELPA](https://melpa.org/#/getting-started) package archive to your Emacs installation. Then install CIDER as follows:

```
M-x package-install RET cider RET
```

Once CIDER has been installed, open the [src/main/genomics_services_monitor/core.cljs](src/main/genomics_services_monitor/core.cljs) file in Emacs. Then, start a CIDER REPL by running:

```
M-x cider-jack-in-cljs
```

![cider-jack-in-cljs](doc/images/cider-jack-in-cljs.png)

A new CIDER REPL buffer will be created, resembling this:

![cider-figwheel-startup](doc/images/cider-figwheel-startup.png)

At the same time, a local dev instance of the site will be served from http://localhost:9500.

From the `core.cljs` buffer, type `C-c M-n M-n` to switch the current REPL namespace to `genomics-services-monitor.core`. The REPL prompt should update to show the current namespace.

You should now have a live REPL connection to the site. Open your browser's console:

![chrome-console-01](doc/images/chrome-console-01.png)

Now, in your REPL, type `(js/console.log "Hello, world")` and press enter:

![repl-hello-world](doc/images/repl-hello-world.png)

The expression is automatically compiled to JavaScript and evaluated in the browser. The message should appear in your browser console:

![console-hello-world](doc/images/console-hello-world.png)

### VS Code - Calva
[Calva](https://calva.io/) is a clojure(script) development environment for [VS Code](https://code.visualstudio.com/). Search for `calva` in the VS Code Extensions marketplace to install it.

Open the `genomics-services-monitor-site` folder in VS Code. Open the VS Code Command Palette (`Ctrl-Shift-P`), and search for `calva`:

![vscode-command-palette-calva-start](doc/images/vscode-command-palette-calva-start.png)

Select "Calva: Start a Project REPL and Connect".

When prompted for a project type, select 'deps.edn + shadow-cljs':

![vscode-command-palette-calva-select-project-type](doc/images/vscode-command-palette-calva-select-project-type.png)

When prompted to select aliases, select `:dev`, and click 'OK':

![vscode-command-palette-calva-select-aliases](doc/images/vscode-command-palette-calva-select-aliases.png)

When prompted to select builds, select ':app' and click 'OK':

![vscode-command-palette-calva-select-builds](doc/images/vscode-command-palette-calva-select-builds.png)
