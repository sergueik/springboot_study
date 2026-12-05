FROM i386/alpine:3.16

USER root
ARG WINE_VERSION=7.8-r0

RUN apk update \
   && apk add --no-cache wine=$WINE_VERSION curl wget \
   && rm -vrf /var/cache/apk/*

# Install winetricks
ARG TAG=20210206

RUN curl -skLo /usr/bin/winetricks https://raw.githubusercontent.com/Winetricks/winetricks/refs/tags/${TAG}/src/winetricks \
    && chmod +x /usr/bin/winetricks
USER root
ARG UID=1000
ARG GID=1000

ENV UID=${UID}
ENV GID=${GID}
ARG USER_NAME=wine
ARG GROUP_NAME=wine
# Create a separate user for Wine
RUN getent group $GROUP_NAME >/dev/null || addgroup -S $GROUP_NAME -g $GID
RUN getent passwd $UID || adduser -h /home/wine -u $UID -s /bin/sh -D -G $GROUP_NAME $USER_NAME --disabled-password --shell /bin/bash

USER wine
WORKDIR /home/wine
ENV WINEDEBUG=${WINEDEBUG:--err}
ENV HOME=/home/wine WINEPREFIX=/home/wine/.wine WINEARCH=win32 PATH="/home/wine/bin:$PATH"
RUN mkdir -p $WINEPREFIX/drive_c/temp 
# Install Winetricks .NET 4.8
# NOTE: not 4.8.1 due to dism
RUN winetricks --force --unattended dotnet48 2>/dev/null \
   && rm -fr /home/wine/.cache

CMD ["/bin/sh"]
