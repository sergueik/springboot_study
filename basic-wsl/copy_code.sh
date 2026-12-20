#!/bin/sh
# also
# lsblk -fnil -oUUID,FSTYPE,MOUNTPOINT
MOUNTDIR=$(lsblk -fniJ -oUUID,FSTYPE,STATE,MOUNTPOINT | jq -cr '.blockdevices[] | select(.fstype == "ntfs")| select(.mountpoint != null)|.mountpoint')

# lsblk -fniJ -oUUID,FSTYPE,STATE,MOUNTPOINT | jq '.blockdevices[] | select(.fstype == "ntfs")| select(.mountpoint != null)'

MOUNTDIR=$(mount |grep fuseblk| grep "${MOUNTDIR}" | awk '{print $3}')
CODE=$(ls -1 copy*.ps1|head -1)
TARGETPATH=/developer/sergueik
cp $CODE $MOUNTDIR/$TARGETPATH
ls -ldtr $MOUNTDIR/$TARGETPATH/* | tail -1
