# Review các biến thể cú pháp ABAP

**Parser được kiểm:** `cce7536`, dùng cấu hình thật của Viewer. Trong báo cáo, *variant* là một dạng của lệnh, *addition* là thành phần tùy chọn như `WHERE`, `STEP` hay `USING KEY`. Đơn vị kiểm là câu nguồn và toán hạng thực tế được trả về. Hai biến thể cùng có thể mang một `objectType`.

## Kết quả có thể tái hiện

| Câu / tùy chọn | Đầu ra parser quan sát được | Tác động với ứng dụng đọc kết quả |
| --- | --- | --- |
| `LOOP AT itab INTO wa WHERE table_line > 0.` | `LOOP_AT_ITAB`, `itab=itab`, `into=wa`, `whereRaw=table_line > 0`; mảng điều kiện có vế trái, toán tử và vế phải | Template có đủ dữ liệu để mô tả điều kiện đơn này. |
| `LOOP AT itab INTO wa FROM 1 TO 5 STEP 2.` | Có `from=1`, `to=5`; số bước 2 chỉ đọc lại được từ câu gốc | Template dùng các trường đã tách có thể mô tả giống vòng lặp mặc định bước 1. |
| `LOOP AT itab INTO wa GROUP BY wa-key INTO DATA(group_key).` | `into=wa`, `groupByRaw=wa-key`; kết quả nhóm không có trường đích riêng trong `extras.loopAtItab` | Cần phân biệt biến nhận dòng và biến nhận nhóm. |
| `SELECT ... GROUP BY carrid HAVING COUNT( * ) > 1 ...` | Có `having` và điều kiện; thiếu `values.groupBy.value` cho `carrid` | Có thể hiện bộ lọc nhóm nhưng bỏ mất cột nhóm. |
| `IF x BETWEEN lo AND hi.` | AST chi tiết có `RangePredicate` với `operand=x`, `lower=lo`, `upper=hi`; `extras.ifCondition.conditions=[]` và vẫn có chuỗi gốc | Hai API phục vụ người đọc khác nhau. Template chỉ duyệt mảng điều kiện sẽ thiếu hai cận. |
| `APPEND ls_row TO lt_rows SORTED BY carrid.` | Đọc được dòng nguồn và bảng đích; không có trường riêng cho `carrid` sau `SORTED BY` | Mất tiêu chí sắp xếp khi chỉ dùng dữ liệu đã tách. |
| RAP `READ ENTITIES OF ...` và `MODIFY ENTITY ... DELETE FROM ...` | Probe đầu trả `UNSUPPORTED_SYNTAX` và không sinh object; probe sau bị xếp vào `MODIFY_AMBIGUOUS` | Trường hợp sau thuộc EML. Cảnh báo nhập nhằng SQL/bảng nội bộ dẫn người đọc đến sai họ lệnh. |

Nguồn ví dụ và cú pháp: [SAP — Internal Tables](https://github.com/SAP-samples/abap-cheat-sheets/blob/5e3abfa2cbe586bdadcabc42d36d2fb7bc8cc50f/01_Internal_Tables.md), [SAP — ABAP SQL](https://github.com/SAP-samples/abap-cheat-sheets/blob/5e3abfa2cbe586bdadcabc42d36d2fb7bc8cc50f/03_ABAP_SQL.md), [hai câu RAP trong mã của SAP, dòng 72–80](https://github.com/SAP-samples/abap-cheat-sheets/blob/5e3abfa2cbe586bdadcabc42d36d2fb7bc8cc50f/src/zbp_demo_abap_rap_draft_m.clas.locals_imp.abap#L72-L80).

## Cách đọc bộ kết quả

- [32 ca LOOP](abap-loop-variants.json) — tra `variantResults` theo câu nguồn, `actual`, `missing` và `diagnostics`. Trong 27 ca ABAP hiện hành, gồm 8 đoạn cú pháp có điều kiện về ngữ cảnh, cả 27 sinh object. Có 11 ca thiếu ít nhất một trường theo tiêu chí của probe. Năm ca còn lại gồm 2 dạng cũ, 2 ca flow logic Dynpro và 1 ca sai cú pháp để đối chứng. Một cờ suy ra từ raw trong script audit không phải là một trường parser cung cấp.
- [Các phép kiểm toán hạng ngoài LOOP](abap-variant-probes.json) — 28 ca thuộc 9 họ lệnh. Trong 26 ca gắn với tài liệu 7.58, 24 đạt mọi assertion và 2 thiếu capture. Hai ca riêng của repo được ghi nhãn riêng. Đạt assertion chỉ có nghĩa là các trường được liệt kê đạt giá trị mong đợi.
- [Kết quả cả 49 cấu hình](abap-config-parse-results.json) — 47 object type, 74 form trong fixture, 571 cặp matcher–câu từ 8 file ABAP của repo. Mỗi form có kết quả chạy với cấu hình riêng và với toàn bộ cấu hình. Chênh lệch giữa hai lần chạy có thể là hành vi phân giải có chủ đích.
- [Chỉ mục statement SAP 7.58](abap-sap-statements.csv) — đủ 297 dòng của [Statements Overview](https://help.sap.com/doc/abapdocu_758_index_htm/7.58/en-US/abenabap_statements_overview.htm). Nhãn trong cột parser_status dựa trên matcher, dispatcher hoặc inventory của repo, không phải kết luận về mọi option của dòng đó.
- [Các trang 7.58 và kết quả parse ví dụ](abap-sap-758-variants.json) — từ chỉ mục và liên kết tới các trang tiền tố `abap`, tìm được 909 URL, đọc được 288; 621 URL trả HTTP 403. Trên phần đọc được, trích 234 mục đánh số Addition/Alternative/Variant và chạy 291 ví dụ; 136 ví dụ có diagnostic. Ca có diagnostic có thể là đoạn mã thiếu ngữ cảnh. Mỗi ví dụ có mã số, các loại object và diagnostic theo dòng. Trang thiếu nguồn được ghi rõ.
- [Bảng tra 7.54](abap-754-variants.csv) và [kết quả JSON](abap-754-variants.json) — snapshot thứ cấp, có 999 trang tiền tố `abap`, 827 khối Syntax, 1.261 tiêu đề Addition/Alternative/Variant, 793 ví dụ được chạy. Các tiêu đề gồm cả mục tổng và mục con. Bản này dùng để tra thêm và có [nguồn riêng](abap-754-variants-provenance.md).
- Đã chạy nguyên file trên tất cả `src/**/*.abap` ở hai snapshot repo ví dụ chính thức của SAP. [Cloud, 60 file](abap-sap-main-results.json) cho 17.738 object và 575 cảnh báo `UNSUPPORTED_SYNTAX`; [Standard v816, 89 file](abap-sap-v816-results.json) cho 19.598 object và 729 cảnh báo cùng loại. Hai snapshot có nội dung trùng. Các con số là lần phát sinh cảnh báo, không phải số biến thể khác nhau.

## Phần chưa xác minh

Chưa có ma trận chứng minh đủ **mọi** biến thể và tổ hợp option của mọi release ABAP. Một số trang chỉ nêu mẫu cú pháp, không có ví dụ chạy độc lập. Đã phân biệt output quan sát được với tính hợp lệ theo ngữ cảnh khai báo, kiểu dữ liệu hoặc DDIC; lần review này không chạy SAP compiler. Với lệnh dùng nhiều trong Viewer, ưu tiên sửa các ca có kỳ vọng toán hạng cụ thể ở bảng đầu và thêm regression test so sánh cả tên trường lẫn giá trị.

## Tái hiện trong workspace hiện tại

Chạy từ thư mục gốc repo. Lệnh cuối xuất toàn bộ input, AST, objects, decls và diagnostics cho một ví dụ SAP theo số thứ tự, dùng cache nguồn của đợt review.

```powershell
Set-Location -LiteralPath 'H:\MyGitProject\Abap'
node work/audit-abap-loop-variants.js
node work/abap-variant-probes.cjs
node work/abap-config-parse-audit.cjs
node work/parse-sap-variants.cjs work/abap-audit.tmp/doc758/inputs.json work/abap-audit.tmp/example.json abapadd-corresponding.htm 1
```
