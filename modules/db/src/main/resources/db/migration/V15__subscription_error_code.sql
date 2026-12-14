-- 購読を読めなかった理由をエラーコード（ErrorCode の SKUAKA-xxxx）でも持つ.
-- 前の版も同時に動けるよう、source_error の列は残し、決まった文言を書き続ける（コードの無い行は、その文言を出す）.
alter table calendar add column source_error_code text default null;
