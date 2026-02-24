#lang racket

(require db
         net/uri-codec)

;; =============================
;; MySQL 接続
;; =============================
(define conn
  (mysql-connect
   #:server "127.0.0.1"
   #:user "cocozip"
   #:password "BB4-QerHVORyNIzr"
   #:database "zipcode_db"))

;; =============================
;; HTML生成
;; =============================
(define (render-page zip addr rows)

  (define result-block
    (cond
      [(null? rows)
       (if (or (and zip (not (string=? zip "")))
               (and addr (not (string=? addr ""))))
           "<div class='card'>該当なし</div>"
           "")]
      [else
       (string-append
        "<div class='card'><h2>検索結果</h2><table>"
        (string-join
         (for/list ([r rows])
           (define zipcode (vector-ref r 0))
           (define pref    (vector-ref r 1))
           (define city    (vector-ref r 2))
           (define town    (vector-ref r 3))
           (define fulladdr (string-append pref city town))
           (format
            "<tr>
               <td><span class='zip'>〒~a-~a</span></td>
               <td><span class='addr'>~a</span></td>
               <td>
                 <div class='btn-box'>
                   <button onclick=\"openMap('~a')\" class='action-btn maps-btn'>MAP</button>
                   <button onclick=\"openAI('~a')\" class='action-btn ai-btn'>AI</button>
                 </div>
               </td>
             </tr>"
            (substring zipcode 0 3)
            (substring zipcode 3)
            fulladdr
            fulladdr
            fulladdr))
         "")
        "</table></div>")]))

  (format #<<HTML
<!DOCTYPE html>
<html>
<head>
<meta charset="UTF-8">
<title>Racket DB サービス</title>
<link rel="icon" href="https://racket-lang.org/img/racket-logo.svg">
<style>
body { margin:0; font-family:sans-serif; background:#f0f2f5; }

.header {
 background:#1a1a1a; color:white;
 padding:0 20px; display:flex;
 align-items:center; justify-content:space-between;
 height:65px;
}

.container { padding:40px; max-width:1000px; margin:auto; }

.search-row { display:flex; gap:20px; margin-bottom:20px; }

.card {
 background:white; padding:25px;
 border-radius:8px;
 box-shadow:0 4px 6px rgba(0,0,0,0.1);
 flex:1;
}

input[type='text'] {
 width:100%; padding:12px;
 border:1px solid #ddd;
 border-radius:4px;
}

button.search-btn {
 width:100%; padding:12px;
 background:#007d9c;   /* Racket Blue */
 color:white; border:none;
 border-radius:4px;
 cursor:pointer; font-weight:bold;
 margin-top:10px;
}
button.search-btn:hover { background:#006080; }

table { width:100%; border-collapse:collapse; margin-top:20px; }
td { border-bottom:1px solid #eee; padding:12px; }

.zip { font-family:monospace; font-weight:bold; color:#5e5086; }
.addr { font-size:1.1rem; }

.btn-box { display:flex; gap:8px; justify-content:flex-end; }

.action-btn {
 padding:8px 14px; border-radius:6px;
 color:white; border:none; cursor:pointer;
 font-size:13px; font-weight:bold;
}
.maps-btn { background:#ea4335; }
.ai-btn { background:#10a37f; }

.nav-btn {
 display:inline-flex;
 align-items:center;
 padding:6px 16px;
 margin-right:12px;
 border-radius:20px;
 text-decoration:none;
 font-size:13px;
 font-weight:bold;
 color:white;
 border:1px solid rgba(255,255,255,0.4);
 background:rgba(255,255,255,0.1);
 transition:all 0.2s ease;
}
.nav-btn:hover {
 background:white;
 color:#007d9c;
 transform:translateY(-1px);
}
</style>

<script>
function openMap(addr){
 window.open('https://www.google.com/maps/search/' + encodeURIComponent(addr),'_blank');
}
function openAI(addr){
 window.open('https://chatgpt.com/?q=' + encodeURIComponent(addr + ' について詳しく教えて'),'_blank');
}
</script>
</head>

<body>

<div class="header">
 <div style="display:flex; align-items:center;">
   <img src="https://racket-lang.org/img/racket-logo.svg"
        style="height:40px;margin-right:15px;">
   <span style="font-size:2rem;font-weight:bold;">
     Racket DB サービス
   </span>
 </div>

 <div style="display:flex; align-items:center;">
   <a href='https://ja.wikipedia.org/wiki/Racket' target='_blank' class='nav-btn'>Info</a>
   <a href='/docs/readme.html' class='nav-btn'>ReadMe</a>
   <img src='https://sv1.etech21.net/assets/eTech21.png'
        style='height:35px;margin-left:10px;'>
   <span style='font-size:1.5rem;color:#ccc;'>e-Tech21.net</span>
 </div>
</div>

<div class="container">

<div class="search-row">
 <div class="card">
  <h2>住所検索</h2>
  <form method="GET">
   <input type="text" name="addr" placeholder="新宿区歌舞伎町"
          value="~a">
   <button type="submit" name="addr-btn" value="1"
           class="search-btn">住所から調べる</button>
  </form>
 </div>

 <div class="card">
  <h2>郵便番号検索</h2>
  <form method="GET">
   <input type="text" name="zip" maxlength="7"
          placeholder="1600021"
          value="~a">
   <button type="submit" name="zip-btn" value="1"
           class="search-btn">番号から調べる</button>
  </form>
 </div>
</div>

~a

</div>
</body>
</html>
HTML
          (or addr "")
          (or zip "")
          result-block))

;; =============================
;; 検索処理
;; =============================
(define (search-zip zip)
  (query-rows conn
   "SELECT zipcode,prefectures,city,town
    FROM zipcode
    WHERE zipcode LIKE ?
    LIMIT 50"
   (string-append zip "%")))

(define (search-addr addr)
  (query-rows conn
   "SELECT zipcode,prefectures,city,town
    FROM zipcode
    WHERE CONCAT(prefectures,city,town) LIKE ?
    LIMIT 50"
   (string-append "%" addr "%")))

;; =============================
;; パラメータ取得
;; =============================
(define (get-param name line)
  (let ([m (regexp-match
            (regexp (format "GET /\\?.*~a=([^ &]+)" name))
            line)])
    (if m (uri-decode (cadr m)) #f)))

;; =============================
;; HTTPサーバ
;; =============================
(define listener (tcp-listen 8125 4 #t))
(printf "Server started on port 8125\n")

(let loop ()
  (define-values (in out) (tcp-accept listener))
  (define request-line (read-line in))

  (define zip      (get-param "zip" request-line))
  (define addr     (get-param "addr" request-line))
  (define zip-btn  (get-param "zip-btn" request-line))
  (define addr-btn (get-param "addr-btn" request-line))

  (define rows
    (cond
      [(and addr-btn addr (not (string=? addr "")))
       (search-addr addr)]
      [(and zip-btn zip (not (string=? zip "")))
       (search-zip zip)]
      [else '()]))

  (define body (render-page zip addr rows))
  (define body-bytes (string->bytes/utf-8 body))

  (fprintf out
           "HTTP/1.1 200 OK\r\nContent-Type: text/html; charset=UTF-8\r\nContent-Length: ~a\r\n\r\n"
           (bytes-length body-bytes))
  (write-bytes body-bytes out)
  (flush-output out)
  (close-input-port in)
  (close-output-port out)

  (loop))

