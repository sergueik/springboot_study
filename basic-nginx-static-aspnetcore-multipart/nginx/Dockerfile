ARG IMAGE=nginx:stable-alpine3.24-slim
FROM $IMAGE

RUN mkdir -p /var/www/js /var/www/images /var/www/css \
    && rm -f /etc/nginx/conf.d/default.conf
ADD static/index.html static/favicon.png /var/www/
ADD static/js /var/www/js/
ADD static/css /var/www/css/
ADD static/images /var/www/images/
COPY ./app.conf /etc/nginx/conf.d/default.conf
