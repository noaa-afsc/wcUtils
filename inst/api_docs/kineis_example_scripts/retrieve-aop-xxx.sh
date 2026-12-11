#!/bin/bash

# Prod env
API_TELEMETRY_URL="https://api.groupcls.com/telemetry/api/v1"

## Test env
#API_TELEMETRY_URL="https://api-test.groupcls.com/telemetry/api/v1"

# Request Url
REQUEST_URL=$API_TELEMETRY_URL/retrieve-kineis-aop

# Request
REQUEST='{
}'

# Make request and format json result
curl -s -X 'POST' \
  $REQUEST_URL \
  -H 'accept: application/octet-stream' \
  -d "$REQUEST" \
  -o aop.bin

echo AOP dumped in aop.bin file


