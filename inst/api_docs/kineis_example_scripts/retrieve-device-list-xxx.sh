#!/bin/bash

# Prod env
AUTH_URL="https://account.groupcls.com/auth/realms/cls/protocol/openid-connect/token"
API_TELEMETRY_URL="https://api.groupcls.com/telemetry/api/v1"

## Test env
#AUTH_URL="https://user.commonservices.pre.aws.groupcls.com/auth/realms/cls/protocol/openid-connect/token"
#API_TELEMETRY_URL="https://api-test.groupcls.com/telemetry/api/v1"

# User / password - To complete
USERNAME="xxx"
PASSWD="xxx"

# Request Url
REQUEST_URL=$API_TELEMETRY_URL/retrieve-device-list

# Request
REQUEST='{
}'

# Retrieve JWT token
ACCESS_TOKEN=`curl -s -X POST  $AUTH_URL  -H "Content-Type: application/x-www-form-urlencoded"   -d "grant_type=password"   -d "client_id=api-telemetry"   -d "username=${USERNAME}"   -d "password=${PASSWD}" | jq -r '.access_token'`
echo $ACCESS_TOKEN
# Make request and format json result
curl -s -X 'POST' \
  $REQUEST_URL \
  -H 'accept: application/json' \
  -H 'Authorization: Bearer '$ACCESS_TOKEN'' \
  -H 'Content-Type: application/json' \
  -d "$REQUEST" | jq 'walk(if type == "number" then tostring else . end)'


