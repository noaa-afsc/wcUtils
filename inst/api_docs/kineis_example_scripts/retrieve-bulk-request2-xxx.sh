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
REQUEST_URL=$API_TELEMETRY_URL/retrieve-bulk

# Request
REQUEST='{
  "pagination": {
    "first": 100,
    "after": "99"
  },
  "retrieveMetadata": true,
  "retrieveRawData": true,
  "retrieveDoppler": true,
  "retrieveGpsLoc": true,
  "retrieveSensors": true,
  "retrieveAdditionnalProperties": true,
  "deviceRefs": [
  ],
  "fromDatetime": "2025-02-10T00:00:00.001Z",
  "toDatetime": "2025-02-11T00:00:00.001Z",
  "datetimeFormat": "DATETIME"
}'

# Retrieve JWT token
ACCESS_TOKEN=`curl -s -X POST  $AUTH_URL  -H "Content-Type: application/x-www-form-urlencoded"   -d "grant_type=password"   -d "client_id=api-telemetry"   -d "username=${USERNAME}"   -d "password=${PASSWD}" | jq -r '.access_token'`


# Make request and format json result
curl -s -X 'POST' \
  $REQUEST_URL \
  -H 'accept: application/json' \
  -H 'Authorization: Bearer '$ACCESS_TOKEN'' \
  -H 'Content-Type: application/json' \
  -d "$REQUEST" | jq 'walk(if type == "number" then tostring else . end)'


