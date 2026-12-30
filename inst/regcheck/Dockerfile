FROM python:3.12-slim

WORKDIR /app

ENV TIKTOKEN_CACHE_DIR=/app/tiktoken

COPY requirements.txt .
RUN pip install --no-cache-dir -r requirements.txt \
 && python -c "import tiktoken; tiktoken.get_encoding('cl100k_base')"

COPY . .

EXPOSE 8000

CMD ["uvicorn", "local_server:app", "--host", "0.0.0.0", "--port", "8000"]
