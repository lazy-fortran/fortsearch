module fortsearch
    !! Full-text search. Everything that a program needs:
    !!
    !!     building    page_t, builder_t, builder_open, builder_add, builder_finish, merge_indexes
    !!     reading     index_t, index_open, index_open_bytes, index_close, index_remove, index_has_site, walk_t, walk_next
    !!     asking      question_t, question_parse, search, answer_t, hit_t, hit_show, finder_t
    !!     storage     block_reader_t, byte_sink_t, range_t, and for files file_reader_t, file_sink_t
    !!                 cache_t, cached_reader_t, cache_open, cache_close, cache_add, cache_remove, cache_pin, hot_ranges
    use fortsearch_build, only: page_t, builder_t, builder_open, builder_add, builder_finish, builder_bytes
    use fortsearch_cache, only: cache_t, cached_reader_t, cache_open, cache_close, cache_add, cache_remove, cache_pin
    use fortsearch_finder, only: finder_t
    use fortsearch_hits, only: hit_t, hit_show
    use fortsearch_hot, only: hot_ranges
    use fortsearch_index, only: index_t, index_open, index_open_bytes, index_close, index_remove
    use fortsearch_layout, only: FOOTER_BYTES
    use fortsearch_merge, only: merge_indexes
    use fortsearch_question, only: question_t, question_parse
    use fortsearch_sources, only: index_has_site
    use fortsearch_search, only: answer_t, search, HITS_MAX, USUAL_EAGER
    use fortsearch_walk, only: walk_t, walk_next
    use fortsearch_storage, only: block_reader_t, byte_sink_t, range_t, file_reader_t, file_sink_t, NAME_MAX
    implicit none
    public
end module fortsearch
