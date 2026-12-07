//! Edits applied to the submodule's `regparse.c` before it is compiled.
//!
//! The submodule stays upstream Onigmo's tree. Where CRuby's copy of a
//! function has moved on, the change is made here, on a copy of the file
//! in `OUT_DIR`, rather than by forking the whole file: each edit names
//! a piece of text that must occur exactly once, so a submodule bump
//! that touches it fails the build instead of compiling something else.

/// `(what the edit is for, text in Onigmo's regparse.c, replacement)`.
pub const EDITS: &[(&str, &str, &str)] = &[
    // Unicode 15.1's GB9c (Indic conjunct break): CRuby 4.0.9's
    // `node_extended_grapheme_cluster` matches a `conjunctCluster` as one
    // more alternative of `core`, ahead of `[^Control CR LF]`. The node
    // array grows by two slots for it; the layout table is CRuby's.
    (
        "GB9c: node array layout",
        r#" * Target       Array name          Index
 *
 *              node_array          0 1 2 3 4 5 6 7 8 9 A B C D E F
 * top_alts     alts[5]             0 1 2 3 4*
 * alts+1       list[4]                   0 1 2 3*
 * list+1       core_alts[7]                  0 1 2 3 4 5 6*
 * core_alts+0  H_list[4]                       0 1 2 3*
 * H_list+1     H_alt2[4]                           0 1 2 3*
 * h_alt2+1     H_list2[3]                              0 1 2*
 * core_alts+4  XP_list[4]                              0 1 2 3*
 * XP_list+1    Ex_list[4]                                  0 1 2 3*
 */
#define NODE_COMMON_SIZE 16
"#,
        r#" * Target          Array name          Index
 *
 *                 node_array          0 1 2 3 4 5 6 7 8 9 A B C D E F G H
 * top_alts        alts[5]             0 1 2 3 4*
 * alts+2          list[4]                   0 1 2 3*
 * list+1          core_alts[8]                  0 1 2 3 4 5 6 7*
 * core_alts+0     H_list[4]                       0 1 2 3*
 * H_list+1        H_alt2[4]                           0 1 2 3*
 * H_alt2+1        H_list2[3]                              0 1 2*
 * core_alts+4     XP_list[3]                              0 1 2*
 * XP_list+1       Ex_list[4]                                  0 1 2 3*
 * core_alts+5     CC_list[3]                                0 1 2*
 * CC_list+1       CC_inner_list[5]                              0 1 2 3 4*
 */
#define NODE_COMMON_SIZE 18
"#,
    ),
    (
        "GB9c: core alternatives",
        r#"       *       | xpicto-sequence
       *       | [^Control CR LF] */
      {
        Node **core_alts = list + 2; /* size: 7 */
"#,
        r#"       *       | xpicto-sequence
       *       | conjunctCluster
       *       | [^Control CR LF] */
      {
        Node **core_alts = list + 2; /* size: 8 */
"#,
    ),
    (
        "GB9c: conjunctCluster",
        r#"        /* [^Control CR LF] */
        core_alts[5] = node_new_cclass();
        if (IS_NULL(core_alts[5])) goto err;
        cc = NCCLASS(core_alts[5]);
"#,
        r#"        /* conjunctCluster := \p{InCB=Consonant} ([\p{InCB=Extend} \p{InCB=Linker}]* \p{InCB=Linker} [\p{InCB=Extend} \p{InCB=Linker}]* \p{InCB=Consonant})+ */
        {
          // \p{InCB=Consonant}
          Node **CC_list = core_alts + 6; /* size: 3 */
          R_ERR(create_property_node(CC_list+0, env, "InCB=Consonant"));

          {
            Node **CC_inner_list = CC_list + 2; /* size: 5 */
            {
              // [\p{InCB=Extend} \p{InCB=Linker}]*
              R_ERR(create_property_node(CC_inner_list+0, env, "InCB=Extend"));
              R_ERR(add_property_to_cc(NCCLASS(CC_inner_list[0]), "InCB=Linker", 0, env));
              R_ERR(quantify_node(CC_inner_list+0, 0, REPEAT_INFINITE));
            }

            // \p{InCB=Linker}
            R_ERR(create_property_node(CC_inner_list+1, env, "InCB=Linker"));

            {
              // [\p{InCB=Extend} \p{InCB=Linker}]*
              R_ERR(create_property_node(CC_inner_list+2, env, "InCB=Extend"));
              R_ERR(add_property_to_cc(NCCLASS(CC_inner_list[2]), "InCB=Linker", 0, env));
              R_ERR(quantify_node(CC_inner_list+2, 0, REPEAT_INFINITE));
            }

            // \p{InCB=Consonant}
            R_ERR(create_property_node(CC_inner_list+3, env, "InCB=Consonant"));

            // ([\p{InCB=Extend} \p{InCB=Linker}]* \p{InCB=Linker} [\p{InCB=Extend} \p{InCB=Linker}]* \p{InCB=Consonant})
            R_ERR(create_node_from_array(LIST, CC_list+1, CC_inner_list));

            // (...)+
            R_ERR(quantify_node(CC_list+1, 1, REPEAT_INFINITE));
          }

          // \p{InCB=Consonant} ([\p{InCB=Extend} \p{InCB=Linker}]* \p{InCB=Linker} [\p{InCB=Extend} \p{InCB=Linker}]* \p{InCB=Consonant})+
          R_ERR(create_node_from_array(LIST, core_alts+5, CC_list));
        }

        /* [^Control CR LF] */
        core_alts[6] = node_new_cclass();
        if (IS_NULL(core_alts[6])) goto err;
        cc = NCCLASS(core_alts[6]);
"#,
    ),
    // The positive buffer that `not_code_range_buf` inverts was leaked
    // (one per UTF-16/32 `\X`); CRuby frees it.
    (
        "\\X: free the inverted buffer",
        "          cc->mbuf = inverted_buf; /* TODO: check what to do with buffer before inversion */\n",
        "          bbuf_free(cc->mbuf);\n          cc->mbuf = inverted_buf;\n",
    ),
];

/// Applies [`EDITS`] to `source`, panicking when an edit's text does not
/// occur exactly once.
pub fn apply(mut source: String) -> String {
    for (what, from, to) in EDITS {
        let count = source.matches(from).count();
        assert!(
            count == 1,
            "onigmo/regparse.c: the text of edit `{what}` occurs {count} times \
             (expected once); update patches/regparse.rs for the new submodule"
        );
        source = source.replacen(from, to, 1);
    }
    source
}
