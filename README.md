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

