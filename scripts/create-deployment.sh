#!/bin/bash

rm -r target/deploy/genomics-services-monitor 2> /dev/null
mkdir -p target/deploy/genomics-services-monitor
mkdir -p target/deploy/genomics-services-monitor/js
cp -r resources/public/favicon.ico target/deploy/genomics-services-monitor
cp -r resources/public/css target/deploy/genomics-services-monitor
cp -r resources/public/images target/deploy/genomics-services-monitor
cp target/public/cljs-out/prod/main_bundle.js target/deploy/genomics-services-monitor/js/main.js
cp resources/public/index_prod.html target/deploy/genomics-services-monitor/index.html
pushd target/deploy > /dev/null
tar -czf genomics-services-monitor.tar.gz genomics-services-monitor
rm -r genomics-services-monitor
popd > /dev/null
