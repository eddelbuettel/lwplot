hash_digest <- function(obj) {
    bytes <- serialize(obj, connection = NULL, version = 2L)

    ## sha256sum
    #tools::sha256sum(bytes = serialize(obj, connection = NULL, ascii = FALSE))

    ## or simpler md5sum which is default for digest::digest
    ## digest hashes the payload, excluding the 14-byte binary header.
    unname(tools::md5sum(bytes = bytes[-seq_len(14L)]))
}
