FROM nginx:alpine
RUN mkdir -p /var/www/js /var/www/images /var/www/css
ADD static/index.html /var/www
ADD static/js /var/www/js/
ADD static/css /var/www/css/
ADD static/images /var/www/images/
RUN  rm -f /etc/nginx/conf.d/default.conf
COPY ./app.conf /etc/nginx/conf.d/
