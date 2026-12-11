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

# Interval (in second) between 2 request
INTERVAL=60

# Initial checkpoint set to 0 (to retrieve data from the last 6 hours)
CHECKPOINT=0

# Request Url
REQUEST_URL=$API_TELEMETRY_URL/retrieve-realtime

# Infinite loop in which a request is done every 60 seconds
while true; do

  REQUEST='{
    "retrieveMetadata": true,
    "retrieveRawData": true,
    "retrieveDoppler": true,
    "retrieveGpsLoc": true,
    "retrieveSensors": true,
    "retrieveAdditionnalProperties": true,
    "deviceRefs": [
    ],
    "datetimeFormat": "DATETIME",
    "fromCheckpoint" : "'$CHECKPOINT'"
  }'

  TIME=`date "+%Y/%m/%d %H:%M:%S"`
  echo $TIME" Requesting ...."
  
  # Retrieve JWT token
  ACCESS_TOKEN=`curl -s -X POST  $AUTH_URL  -H "Content-Type: application/x-www-form-urlencoded"   -d "grant_type=password"   -d "client_id=api-telemetry"   -d "username=${USERNAME}"   -d "password=${PASSWD}" | jq -r '.access_token'`

  # Make request and format json result
  RESULT=`curl -s -X 'POST' \
    $REQUEST_URL \
   -H 'accept: application/json' \
    -H 'Authorization: Bearer '$ACCESS_TOKEN'' \
    -H 'Content-Type: application/json' \
    -d "$REQUEST"`

  # Retrieve checkpoint from the result
  CHECKPOINT=`echo $RESULT | jq '.checkpoint'`

  # Format json result
  echo $RESULT | jq 
  
  # Wait 60 seconds before making the next request
  sleep $INTERVAL
done


