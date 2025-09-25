
## 7. Return a file

### Start

echo -n 'Hello, World!' > /tmp/foo
./your_program.sh --directory /tmp/

### Test

curl -i http://localhost:4221/files/foo
curl -i http://localhost:4221/files/non_existant_file

cat /tmp/foo | wc -c


## 8. Read request body

### Start

./your_program.sh --directory /tmp/

### Test

curl -v --data "12345" -H "Content-Type: application/octet-stream" http://localhost:4221/files/file_123

curl -v --data "orange banana pear apple pear blueberry strawberry grape" -H "Content-Type: application/octet-stream" http://localhost:4221/files/file_fruits


## 9. Compression headers

### Start

./your_program.sh

### Test

curl -v -H "Accept-Encoding: gzip" http://localhost:4221/echo/abc
