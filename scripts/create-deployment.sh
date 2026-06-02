#!/bin/bash

rm -r target/deploy/genomics-services-monitor 2> /dev/null
mkdir -p target/deploy/genomics-services-monitor
mkdir -p target/deploy/genomics-services-monitor/js
cp -r resources/public/favicon.ico target/deploy/genomics-services-monitor
cp -r resources/public/css target/deploy/genomics-services-monitor
cp -r resources/public/images target/deploy/genomics-services-monitor
cp resources/public/js/main.js target/deploy/genomics-services-monitor/js/main.js
cp resources/public/index.html target/deploy/genomics-services-monitor/index.html
