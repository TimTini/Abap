# Review cấu trúc parser và Viewer

Ngày 2026-12-02. Mốc ban đầu `826142b` trên `main`, working tree sạch.

- [x] Đọc quy tắc repo, manifest, entrypoint, loader, runner, bộ build và harness. Hai reviewer đọc độc lập parser và Viewer.
- [x] Tái hiện stack trace sai file trong harness bằng một method không tồn tại. V8 báo `viewer/index.html:35` cho lỗi phát ra từ service registry.
- [x] Khoanh vùng điểm nóng Template, các dependency được sao chép và cách normalizer xử lý config cũ. Giữ contract parser, API Viewer và chế độ offline.
- [x] Harness dùng script thật của Viewer. Stack trace giữ tên file nguồn. README có bảng triệu chứng, symbol và focused test. `rg` bỏ qua hai bản sinh. Runner nhận lại focus `inline-field-symbol-paths`.
- [x] Tách phần dựng statement model khỏi AST và diagnostics trong cùng parser canonical. Bỏ modal cũ không có caller, các nhánh chuẩn hóa style không thể chạy và những hằng không được dùng trong bảy service Viewer.

## Quyết định kiến trúc

Giữ parser canonical, JSON công khai, script loader offline và bộ fixture. Có thể tách chi phí dựng AST khỏi luồng Render ngay ở ranh giới giữa hai API mà không thay đổi dữ liệu. Một bản viết lại toàn bộ phải tái tạo cả liên kết khai báo, PERFORM lồng nhau, config cũ và hai cách phân phối Viewer. Hai lỗi ngữ nghĩa tìm được bên dưới đều có fixture nhỏ, có thể sửa và nghiệm thu riêng.

| Ưu tiên | Bằng chứng | Thay đổi tiếp theo và điều kiện nghiệm thu |
| --- | --- | --- |
| 1. Sửa cây nhánh điều kiện | Trong `parseStatements`, chỉ `ELSE` kết thúc frame `IF`. Với `IF a = 1. WRITE 1. ELSEIF a = 2. WRITE 2. ELSE. WRITE 3. ENDIF.`, hai lệnh WRITE đầu ở cùng `IF.children`. Detailed AST có `ElseIf` trong `children` nhưng `branches` chỉ có `Else`. Không có diagnostic. | Chốt cây mong đợi của API cũ, thêm fixture có hai ELSEIF và IF lồng. Kiểm `parent`, `children`, `branches`, phạm vi dòng và thứ tự block Template. Thay đổi này ảnh hưởng caller đang đọc cây nên không trộn vào refactor bảo toàn output. |
| 2. Tách editor khỏi Template preview | `viewer/app/template/01-path-resolver.js` còn 9.722 dòng. Riêng `openTemplateConfigModal` chiếm gần 1.860 dòng tính đến hàm kế tiếp. Resolver, vị trí cuộn, import config và event handler cùng nằm trong một closure. | Tách phần tạo và sửa bản nháp Template Form trước. Editor giữ draft và DOM riêng, gọi logic preview hiện có. Giữ API công khai và khóa localStorage. Kiểm mở, sửa, apply, hủy và round-trip Excel/config trên cả hai entrypoint. |
| 3. Thu hẹp nơi cập nhật render state | `parseFromTextarea` tạo model, migrate override, dựng registry và render. `selectPerformSourceCandidate`, phần lưu description và navigation cùng sửa hoặc làm mới cache/preview. Đây là các đường cần trace khi giao diện hiển thị dữ liệu cũ. | Bắt đầu từ hai thao tác đổi nguồn PERFORM và sửa description. Ghi rõ dữ liệu dẫn xuất nào cần dựng lại, có cần giữ vị trí cuộn hay cập nhật gutter. Dùng regressions hiện có cho hai luồng trước khi hợp nhất các bước thực sự giống nhau. |
| 4. Nhận diện method có namespace | `parseMethodCallExpressionFromRaw` yêu cầu tên class bắt đầu bằng chữ hoặc dấu gạch dưới. `/foo/cl_bar=>run( lv_a ).` cho 0 legacy objects và diagnostic `UNSUPPORTED_SYNTAX`. Khi thêm vế trái, kết quả là `ASSIGNMENT`. | Thêm hai fixture cạnh ca `lcl_demo=>run( lv_a ).`. Sửa nhận dạng đích gọi ở parser rồi kiểm `CALL_METHOD`, assignment target và `extras.callMethod`. |

Một tài liệu cần đồng bộ ở lần cập nhật quy tắc tiếp theo là mục Output trong `AGENTS.md`. Giao diện thực tế cung cấp hai tab Template và Data. File `output/01-output-render.js` vẫn giữ helper dùng chung. Test `node tests/run.js viewer output-removal` xác nhận tab Output cũ đã được bỏ.

## Kiểm chứng và giới hạn

- Đối chiếu JSON trước và sau với `826142b` cho cả `parseAbapText` và `parseAbapTextDetailed` trên 8 file ABAP của repo và 100 đầu vào sinh có seed `20261202`. Cả 216 so sánh bằng nhau. So sánh thêm 150 config style lồng nhau với bản cũ và chạy chuẩn hóa lần hai để kiểm tính lũy đẳng. Đây là chạy thử có seed, chưa phải chứng minh hình thức.
- Node v26.13.0, mẫu `examples/deep_form_demo.abap`, 49 rule. Sau làm nóng, bảy lượt mỗi bản đổi thứ tự xen kẽ. Trung vị `parseAbapText` từ 1.050 ms (863–1.281) xuống 32 ms (20–41). Phạm vi đo chỉ gồm lời gọi parser, kiểm JSON sau mỗi lượt.
- Chromium headless, cùng Viewer offline, đổi giữa parser của `826142b` và parser mới trên cùng trang, cùng input 1.867 dòng. Đo từ click Render đến sau hai animation frame, kiểm preview và JSON. Năm lần mỗi bản sau làm nóng. Trung vị từ 1.140 ms (969–1.917) xuống 71 ms (67–80). Đây là số trên một máy và một mẫu, chưa đo heap, các cỡ input khác hoặc số token các model dùng.
- Các focused test trong bảng README chạy bằng Node và không cần build trước khi đọc source. Build lại HTML bằng `uv run python scripts/build-inline-viewer.py` khi source Viewer hoặc parser được nhúng thay đổi.
- Sau khi cập nhật metadata lên `v2026.12.02-r97` và sinh lại inline HTML, parser 108/108, fast 228/228, full 238/238. Ba lệnh kiểm độ mới của config, sample, inline HTML và kiểm cú pháp 11 file JS thay đổi đều trả exit code 0.
- Mở cả hai entrypoint qua `file://` trong Chromium offline, tắt cache, reload rồi Render input ba statement. Tab Data hiện biến và tab Template có ba block trên cả hai bản. Không có lỗi console, page error hoặc request HTTP(S).
- Một lượt Chrome độc lập qua localhost đã đổi nguồn của FORM có ba call site, xác nhận hai selector đồng bộ, lưu/xóa mô tả trong Data, đọc lại clipboard sau Copy All, tải config và import qua giao diện trên cả hai bản. Không có request lỗi hoặc console error. Môi trường localhost ghi nhận request do AdGuard chèn. Lượt `file://` offline nêu trên kiểm riêng ứng dụng khi ngắt mạng.
- Ba subagent `gpt-5.6-luna` ở effort `high` phụ trách parser, Viewer và harness. Có review chéo diff sau khi sửa. Nhánh bàn giao cục bộ là `codex/abap-architecture-review`.

## Áp dụng bốn đề xuất sau review

Mốc đầu 4c94683. Phạm vi gồm cây ELSEIF, method có namespace, Template Form editor và cập nhật preview khi đổi nguồn hoặc mô tả. Kiểm từng contract trước khi build lại cả hai entrypoint.

Đã thực hiện cả bốn thay đổi trong r98. Parser có regression cho cả legacy objects và AST. Resolver giảm từ 9.722 xuống 7.824 dòng, editor có file riêng. Data và PERFORM dùng chung bước xóa cache rồi render, PERFORM giữ riêng việc dựng lại cây và cập nhật gutter.

- Parser 111/111, fast 232/232, full 242/242. Tám fixture giữ nguyên thứ tự, loại và ID của 893 statement. Kiểm 80 cây nhánh lồng sinh với seed 20261202 trên parser thực tế. Chưa chạy prover.
- Kiểm Chromium qua file:// trên hai bản split/inline. Back bỏ draft, Apply lưu draft, clipboard Excel copy/paste và áp lại dữ liệu thành công. Ba selector FORM đồng bộ sang gv_second, vị trí cuộn giữ 534 px, gutter còn đích ở dòng 8. Save/clear mô tả trong Data cập nhật nội dung Template.
- Kiểm độ mới của sample, config và HTML inline. Review chéo phát hiện thiếu binding gutter khi đổi nguồn; đã sửa và chạy lại regression lẫn trình duyệt. Không chạy SAP hoặc ứng dụng Excel desktop.
