# syntax=docker/dockerfile:1
FROM python:3.12-slim AS base
ARG VERSION=1.0
ENV PYTHONUNBUFFERED=1 \
    APP_HOME=/app
WORKDIR $APP_HOME
COPY requirements.txt .
RUN pip install --no-cache-dir -r requirements.txt && \
    rm -rf /root/.cache
COPY . .
EXPOSE 8000
CMD ["python", "-m", "app", "--port", "8000"]
