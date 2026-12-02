# Rà tiếp biến thể SAP từ parser đến Template
Mốc 24beb5f. Đối chiếu nguồn SAP, chạy ví dụ trong bản 7.58, kiểm riêng từng ca có kỳ vọng rõ tại parser và ô Excel. Gói độc lập gồm bảng nội bộ, xử lý chuỗi và họ CALL. Root kiểm các họ khác, tích hợp và kiểm bản offline.

Kiểm lại mốc r100 ở cả parser và DOM phát hiện các ca mất mode CLEAR, biểu thức DO/CHECK, SQL SET/WHERE/FROM, transaction code, nhóm đích RFC, tham số positional và các dòng WITH bị lặp. Đã bổ sung assertion giá trị và thứ tự ô, giữ snapshot trước sửa. Với các lệnh lá chưa có mô hình riêng, parser trả phần toán hạng nguyên văn trong values.raw và Template dùng cùng nội dung.

Nguồn chính là [chỉ mục SAP 7.58](https://help.sap.com/doc/abapdocu_758_index_htm/7.58/en-US/abenabap_statements_overview.htm). Đợt cập nhật đọc được 969/1.115 trang đã phát hiện; 146 trang trả HTTP 403, trong đó 119 trang shortref. Có 903 ví dụ và 903 tiêu đề Addition/Alternative/Variant được trích; 439 tiêu đề có ví dụ cùng section theo trình trích. Các số này đếm những đối tượng khác nhau. Bộ phát lại kiểm object đã render, bảng có nội dung và toán hạng raw chưa gắn declaration. Với các ca sửa cụ thể, test DOM kiểm giá trị và thứ tự ô. Không dùng số bảng render để suy ra đúng nghĩa từng option SAP.

Tái hiện bằng PowerShell từ thư mục repo, với Playwright và Chromium đã có trên máy kiểm:

```powershell
Set-Location -LiteralPath 'H:\MyGitProject\Abap'
uv run python work/read-sap-variants.py work/abap-audit.tmp/doc758
$env:CHROMIUM_PATH = Join-Path $env:LOCALAPPDATA 'ms-playwright/chromium-1248/chrome-win64/chrome.exe'
node work/check-sap-template.cjs work/abap-audit.tmp/doc758/inputs.json viewer/index.inline.html work/abap-audit.tmp/replay.json
```

## Bằng chứng trên bản offline r101
- Báo cáo theo trang và số thứ tự ví dụ: [abap-758-template-results.json](abap-758-template-results.json). SHA-256 của HTML được lưu trong báo cáo. Chạy Chromium ở chế độ offline trên bản sao độc lập; 903 ví dụ thuộc 485 trang, sinh 6.659 bảng có nội dung, 0 bảng rỗng và 0 lỗi JavaScript. So khớp trực tiếp 433 toán hạng raw chưa bind với ô tương ứng; không có sai khác.
- 47 cảnh báo phân loại nhập nhằng trong 36 ví dụ. 928 cảnh báo UNSUPPORTED_SYNTAX có span đúng một dấu chấm, chủ yếu ở chỗ ví dụ SAP lược mã. Không có span chứa từ khóa lệnh nào bị báo UNSUPPORTED_SYNTAX. Không suy diễn loại SQL/ITAB khi thiếu thông tin khai báo hay DDIC.
- Chromium tại 1440 px và 390 px; kiểm Data/Template, description, FORM source, copy và import. Clipboard HTML đạt 7 ca của r100 và 7 ca mới (SQL, chuỗi, SUBMIT, transaction, Native SQL và C CALL). 256 ca ngẫu nhiên có seed 12022026 kiểm table-expression assignment và UPDATE chứa subquery, dấu phẩy và khoảng trắng trong literal.
- Chưa chạy SAP compiler, DDIC, Excel desktop hoặc model checker. Chưa có assertion cho từng option trong các mục SAP không có ví dụ độc lập.
- npm test chạy trên bản release: 273 test đạt. Bộ fast ở checkpoint trước build: 262 test đạt. Config, mẫu mặc định và HTML inline đều qua kiểm tra freshness.
