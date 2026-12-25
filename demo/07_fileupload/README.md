File upload demo.

This demo presents a HTML upload form, which allows to send one or multiple files to the server.
The server side code stores the received files in the current directory.

The requests are parsed by the unit `source/optional/djFileUploadHelper.pas`. It passes every part of the form to a handler method, both files and the values of other input fields. A malformed request is answered with status code 400.

Please note:

- An uploaded file overwrites an existing file with the same name.
- Uploads are held in memory, so this demo is not suitable for very large files.

References: https://datatracker.ietf.org/doc/html/rfc7578 Returning Values from Forms: multipart/form-data (which obsoletes RFC 2388)
