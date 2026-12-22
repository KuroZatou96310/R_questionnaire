FROM --platform=linux/amd64 rocker/shiny:latest

ENV DEBIAN_FRONTEND=noninteractive \
    LANG=C.UTF-8 \
    LC_ALL=C.UTF-8

# アプリで使うフォント、追加パッケージのシステム依存
RUN apt-get update && apt-get install -y --no-install-recommends \
        fonts-noto-cjk \
        libfontconfig1-dev \
        libfribidi-dev \
        libharfbuzz-dev \
        libtiff-dev \
        libuv1-dev \
        openssh-server \
    && rm -rf /var/lib/apt/lists/*

# rocker/shiny に含まれるパッケージは再インストールせず、不足分だけ追加
RUN install2.r --error --skipinstalled -n -1 \
        qrcode DBI RSQLite showtext ggplot2 wordcloud uuid


# アプリ配置
RUN rm -rf /srv/shiny-server/*

COPY src/ /srv/shiny-server/
COPY shiny-server.conf /etc/shiny-server/shiny-server.conf

RUN install -d -m 700 -o shiny -g shiny /srv/shiny-server/data

EXPOSE 3838
