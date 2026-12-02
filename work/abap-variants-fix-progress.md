# Sửa các biến thể từ review fbe4bde
Parser LOOP, điều kiện khoảng, SELECT/APPEND và EML; Template mặc định và clipboard Excel; kiểm parser, Viewer DOM, Chromium và bản offline độc lập. Giữ kết quả audit cũ làm mốc trước sửa.

- Parser: 28 ca từ review (149/149 điều kiện), 29 ca LOOP và 128 ca điều kiện khoảng với seed 1202.
- Template: Chromium chạy bản offline cô lập. Kiểm clipboard HTML cho 7 biến thể phát hiện SELECT GROUP BY nhiều cột bị mất cột thứ hai khi render. Đã dùng đầy đủ groupByRaw, thêm assertion DOM và chạy lại clipboard đạt 7/7.
- Sau lần sửa cuối: npm test 252/252, npm run test:fast 242/242, build inline/config/sample --check đạt. Viewer v2026.12.02-r100. Chưa chạy SAP hoặc Excel desktop.
