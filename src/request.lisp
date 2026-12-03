(in-package :unpyo)

(defstruct request
  socket
  ;; リクエストヘッダー（と、一緒に届いたボディの先頭）を読むバッファ。ヘッダーがこれに
  ;; 収まらないと too large request header のエラーにする。前段の nginx が通す大きさ
  ;; （large_client_header_buffers の既定で 4 x 8k）より大きくしておく。
  (buffer (make-array +max-header+ :element-type '(unsigned-byte 8)))
  method
  path
  params
  (%headers +unbound+)
  (body-start 0)
  (body-end 0)
  %body
  (cleanup ()))

(defun reset-request (request socket)
  (setf (request-socket request) socket
        (request-method request) nil
        (request-path request) nil
        (request-params request) nil
        (request-%headers request) +unbound+
        (request-body-start request) 0
        (request-body-end request) 0
        (request-%body request) nil
        (request-cleanup request) ()))

(defun request-uri (request)
  (let ((path (request-path request)))
    (aif (position #\? path)
         (subseq path 0 it)
         path)))

(defun request-query-string (request)
  (let ((path (request-path request)))
    (aif (position #\? path)
         (subseq path (1+ it))
         nil)))

(let ((key1 (chunk "Content-Type"))
      ;; webpack-dev-server が小文字にしちゃう https://github.com/webpack/webpack-dev-server/issues/534
      (key2 (chunk "content-type")))
  (defun request-content-type (request)
    (awhen (cdr (or (assoc key1 (request-headers request) :test #'chunk=)
                    (assoc key2 (request-headers request) :test #'chunk=)))
      (request-header-value-string it))))

(let ((key1 (chunk "Content-Length"))
      (key2 (chunk "content-length")))
  (defun request-content-length (request)
    (awhen (cdr (or (assoc key1 (request-headers request) :test #'chunk=)
                    (assoc key2 (request-headers request) :test #'chunk=)))
      (parse-integer (request-header-value-string it)))))

(let ((key1 (chunk "Cookie"))
      (key2 (chunk "cookie")))
  (defun request-cookie (request)
    (awhen (cdr (or (assoc key1 (request-headers request) :test #'chunk=)
                    (assoc key2 (request-headers request) :test #'chunk=)))
      (request-header-value-string it))))

(defun request-header-value-string (chunk)
  (ppcre:regex-replace-all (ppcre:create-scanner "^\\s+" :multi-line-mode t) (chunk-to-string chunk) "" ))

(defun request-headers (request)
  (if (eq (request-%headers request) +unbound+)
      (setf (request-%headers request)
            (loop with buffer = (request-buffer request)
                  with i = (position #.(char-code #\cr) buffer)
                  until (search #.(sb-ext:string-to-octets (format nil "~c~c~c~c" #\cr #\lf #\cr #\lf))
                                buffer :start2 i :end2 (+ i 4))
                  collect (let* ((colon (position #.(char-code #\:) buffer :start (+ i 3)))
                                 (key (make-chunk :vector buffer :start (+ i 2) :end colon))
                                 (cr (request-header-value-end-position buffer (1+ colon)))
                                 (val (make-chunk :vector buffer :start (1+ colon) :end cr)))
                            (setf i cr)
                            (cons key val))))
      (request-%headers request)))

(defun request-header-value (name &optional (*request* *request*))
  (awhen (cdr (assoc (chunk name) (request-headers *request*) :test #'chunk-equal))
    (request-header-value-string it)))

(defun request-header-value-end-position (buffer start)
  (let* ((cr (position #.(char-code #\cr) buffer :start start))
         (next-line (aref buffer (+ cr 2))))
    (if (or (= next-line #.(char-code  #\space))
            (= next-line #.(char-code  #\tab)))
        (request-header-value-end-position buffer (+ cr 2))
        cr)))

(defun param (&rest keys)
  (apply #'%param (request-params *request*) keys))

(defun (setf param) (value &rest keys)
  (setf (request-params *request*)
        (%%prepare-params (mapcar (lambda (x)
                                    (typecase x
                                      (string x)
                                      (t (string-downcase x))))
                                  keys)
                          value
                          (request-params *request*))))

(defun %param (params &rest keys)
  (reduce (lambda (value key)
            (if (atom value)
                value
                (typecase key
                  (number
                   (nth key value))
                  (symbol
                   (cdr (assoc key value :test 'string-equal)))
                  (t
                   (cdr (assoc key value :test 'equal))))))
          keys
          :initial-value params))

(defparameter *max-param-elements* 10000
  "添字付きのパラメータ(a[N]=x や a[]=x)で作るリストの要素数の、1 リクエストあたりの上限。")

(defvar *param-elements* nil
  "今のリクエストで、添字付きのパラメータから作った要素数。リクエストの解析中でなければ nil で、数えない。")

(defun count-param-elements (count)
  "a[999999999]=x や a1[1000]=&a2[1000]=... のような添字、大量の a[]= で、巨大なリストを作らせない。"
  (when (and *param-elements*
             (> (incf *param-elements* count) *max-param-elements*))
    (error 'http-parse-error
           :format-control "Too many indexed parameter elements! (~a > ~a)"
           :format-arguments (list *param-elements* *max-param-elements*))))

(defparameter *max-param-depth* 32
  "a[b][c] 形式のパラメータ名の、入れ子の深さ([ の数)の上限。")

(defun param-keys (name)
  "a[b][c] 形式のパラメータ名を、鍵のリスト (\"a\" \"b\" \"c\") にする。"
  ;; %%prepare-params は鍵の数だけ再帰するので、深く重ねた名前でスタックをあふれさせない。
  (let ((depth (count #\[ name)))
    (when (> depth *max-param-depth*)
      (error 'http-parse-error
             :format-control "Parameter name is nested too deeply! (~a > ~a)"
             :format-arguments (list depth *max-param-depth*))))
  (mapcar (lambda (x) (string-right-trim "]" x))
          (split-sequence:split-sequence #\[ name)))

(defun prepare-params (request request-header-length read-length)
  (let ((*param-elements* 0))
    (setf (request-params request)
          (aif (request-query-string request)
               (%prepare-params it)
               nil))
    (when (member (request-method request) '(:post :patch :put))
      (setf (request-body-start request) (+ 4 request-header-length) ;4 is crlfcrlf
            (request-body-end request) read-length)
      (let ((content-type (request-content-type request)))
        (cond ((alexandria:starts-with-subseq "application/x-www-form-urlencoded"
                                              content-type)
               (parse-request-body request))
              ((alexandria:starts-with-subseq "multipart/form-data"
                                              content-type)
               (parse-multipart-form-data request))
              ((alexandria:starts-with-subseq "application/json" content-type)
               (request-json-body-to-params request)))))))

(defun %prepare-params (query-string)
  (let (params)
    (loop for %k=%v in (split-sequence:split-sequence #\& query-string)
          for (%k %v) = (split-sequence:split-sequence #\= %k=%v)
          for k = (percent-decode %k)
          for v = (percent-decode %v)
          when (and k v)
            do (setf params (%%prepare-params (param-keys k) v params)))
    params))

(defun %%prepare-params (ks v params)
  (if (endp ks)
      v
      (let ((key (car ks)))
        (if (every #'digit-char-p key)
            (progn
              (setf key (or (parse-integer key :junk-allowed t) (length params)))
              (let ((lack (1+ (- key (length params)))))
                (when (plusp lack)
                  ;; 飛んだ添字を埋める分も、末尾に足す分も数える。
                  (count-param-elements lack)
                  (setf params (nconc params (make-list lack))))
                (setf (nth key params) (%%prepare-params (cdr ks) v (nth key params)))
                params))
            (let ((assoc (assoc key params :test 'equal)))
              (if (and assoc (consp (cdr assoc)))
                  (progn (rplacd assoc (%%prepare-params (cdr ks) v (cdr assoc)))
                         params)
                  (acons key (%%prepare-params (cdr ks) v nil) params) ))))))

(defun parse-request-body (request)
  (setf (request-params request)
        (append (%prepare-params (request-body request))
                (request-params request))))

(defun rfc2388::make-tmp-file-name ()
  (temporary-file::generate-random-pathname "/tmp/unpyo/%" 'temporary-file::generate-random-string))

(defun parse-multipart-form-data (request)
  (let ((boundary (cdr (rfc2388:find-parameter
                        "boundary"
                        (rfc2388:header-parameters
                         (rfc2388:parse-header (request-content-type request) :value)))))
        (body (request-body request :latin1)))
    (when boundary
      (setf (request-params request)
            (append
             (loop for part in (rfc2388:parse-mime body boundary)
                   for headers = (rfc2388:mime-part-headers part)
                   for content-disposition-header = (rfc2388:find-content-disposition-header headers)
                   for name = (cdr (rfc2388:find-parameter
                                    "name"
                                    (rfc2388:header-parameters content-disposition-header)))
                   when name
                     collect (cons name
                                   (let ((contents (rfc2388:mime-part-contents part)))
                                     (if (pathnamep contents)
                                         (progn
                                           (push (lambda () (delete-file contents))
                                                 (request-cleanup request))
                                           (list contents
                                                 (decode-file-name (rfc2388:get-file-name headers))
                                                 (rfc2388:content-type part :as-string t)))
                                         (sb-ext:octets-to-string
                                          (map '(vector (unsigned-byte 8) *) #'char-code contents))))))
             (request-params request))))))

(defun decode-file-name (file-name)
  (sb-ext:octets-to-string
   (sb-ext:string-to-octets file-name :external-format :latin1)
   :external-format :utf8))

(defparameter *max-json-depth* 32
  "application/json の本体の、配列とオブジェクトの入れ子の深さの上限。")

(defun decode-json-body (string)
  "JSON を読む。配列とオブジェクトの入れ子が *max-json-depth* を超えたら、http-parse-error にする。"
  ;; cl-json は入れ子の数だけ再帰するので、[[[[... と深く重ねた本体でスタックをあふれさせない。
  ;; スタックがあふれたときのエラーは error ではないので、request-loop で捕まらない。
  (let ((depth 0)
        (beginning-of-array json:*beginning-of-array-handler*)
        (end-of-array json:*end-of-array-handler*)
        (beginning-of-object json:*beginning-of-object-handler*)
        (end-of-object json:*end-of-object-handler*))
    (flet ((down ()
             (when (> (incf depth) *max-json-depth*)
               (error 'http-parse-error
                      :format-control "JSON is nested too deeply! (> ~a)"
                      :format-arguments (list *max-json-depth*))))
           (up ()
             (decf depth)))
      (let ((json:*beginning-of-array-handler*
              (lambda () (down) (funcall beginning-of-array)))
            (json:*end-of-array-handler*
              (lambda () (up) (funcall end-of-array)))
            (json:*beginning-of-object-handler*
              (lambda () (down) (funcall beginning-of-object)))
            (json:*end-of-object-handler*
              (lambda () (up) (funcall end-of-object))))
        (json:decode-json-from-string string)))))

(defun request-json-body-to-params (request)
  (aif (request-body request)
   (setf (request-params request)
         (decode-json-body it))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; stream
(defclass request-stream (trivial-gray-streams::fundamental-binary-input-stream)
  ((request :initarg :request)))

(defun request-stream (request)
  (make-instance 'request-stream :request request))

(defmethod trivial-gray-streams:stream-read-sequence ((stream request-stream)
                                                      sequence
                                                      start end &key &allow-other-keys)
  (with-slots (request) stream
    (with-slots (body-start body-end buffer socket) request
      (when (< body-start body-end)
        (replace sequence buffer
                 :start1 start :end1 end
                 :start2 body-start :end2 body-end)
        (let ((size (min (- end start) (- body-end body-start))))
          (incf body-start size)
          (incf start size)
          (when (= start end)
            (return-from trivial-gray-streams:stream-read-sequence start))))
      (loop for n = (sb-sys:with-pinned-objects (sequence)
                      (sb-posix:read (sb-bsd-sockets:socket-file-descriptor socket)
                                     (sb-sys:sap+ (sb-sys:vector-sap sequence) start)
                                     (- end start)))
            do (incf start n)
               (when (or (= start end)
                         (zerop n))
                 (loop-finish)))))
  start)

(defun request-body (&optional (request *request*) (external-format :utf8))
  (sif (request-%body request)
       it
       (setf it
             (let ((content-length (request-content-length request)))
               (if content-length
                   (let* ((buffer (fast-io:make-octet-vector content-length))
                          (stream (request-stream request)))
                     (read-sequence buffer stream)
                     (sb-ext:octets-to-string buffer :external-format external-format))
                   "")))))

#|
(defun cookie (name)
  (and *request*
       (or
        (loop for cookie in (slot-value *request* 'set-cookies)
                thereis (and (string= name (cookie-name cookie))
                             (cookie-value cookie)))
        (awhen (env "Cookie")
          (let ((value (cadr (find name (mapcar (lambda (x)
                                                  (cl-ppcre:split "=" x :limit 2))
                                                (cl-ppcre:split ";\\s*" it))
                                   :test #'string=
                                   :key #'car))))
            (and value (percent-decode value :utf-8)))))))

(defun request-uri ()
  (env "REQUEST_URI"))

(defun (setf content-type) (value)
  (setf (header "Content-Type") value))

(defun authorization ()
  (let ((authorization (env "Authorization")))
    (ppcre:register-groups-bind (data) ("Basic \(.*\)" authorization)
      (let ((user-password (base64:base64-string-to-string data)))
        (awhen (position #\: user-password)
          (values (subseq user-password 0 it)
                  (subseq user-password (1+ it))))))))

(defun require-authorization (&optional (realm "Unpyo"))
  (setf (status) 401
        (header "WWW-Authenticate")
        (format nil "Basic realm=\"~A\"" (quote-string realm))))
|#
