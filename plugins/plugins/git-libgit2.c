/* A function returns 0, or 1 where it may find nothing, or -1 with
   tg_message saying why. A list is NUL-terminated records in a buffer the
   caller frees with free. */
#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <strings.h>
#include <sys/stat.h>
#include <unistd.h>
#include <git2.h>
#include <git2/sys/config.h>

#define HEADS "+refs/heads/*:refs/heads/*"

/* Calls run on any of Tuna's threads. */
static __thread char message[1024];

const char *tg_message(void) { return message; }

static int fail(const char *what) {
  const git_error *e = git_error_last();
  snprintf(message, sizeof message, "%s: %s", what,
           e && e->klass != GIT_ERROR_NONE ? e->message : "failed");
  return -1;
}

static int fail_errno(const char *what, const char *path) {
  snprintf(message, sizeof message, "%s %s: %s", what, path, strerror(errno));
  return -1;
}

/* libgit2 sets no time limit of its own, so a server that stops answering
   would hold a start for ever. A server that is still packing sends
   keepalives every few seconds, so a minute of silence is one that has
   stopped; a connection takes longer than half a minute only on a network
   that will not carry the fetch. */
int tg_init(void) {
  if (git_libgit2_init() < 0) return fail("libgit2 cannot start");
  if (git_libgit2_opts(GIT_OPT_SET_SERVER_CONNECT_TIMEOUT, 30000) < 0 ||
      git_libgit2_opts(GIT_OPT_SET_SERVER_TIMEOUT, 60000) < 0)
    return fail("timeout");
  return 0;
}

struct buffer {
  char *data;
  size_t length, capacity;
};

static int add(struct buffer *b, const char *record) {
  size_t n = strlen(record) + 1;
  if (b->length + n > b->capacity) {
    size_t capacity = b->capacity ? b->capacity : 4096;
    while (b->length + n > capacity) capacity *= 2;
    char *data = realloc(b->data, capacity);
    if (data == NULL) {
      snprintf(message, sizeof message, "out of memory");
      return -1;
    }
    b->data = data;
    b->capacity = capacity;
  }
  memcpy(b->data + b->length, record, n);
  b->length += n;
  return 0;
}

static void give(struct buffer *b, char **data, size_t *length) {
  *data = b->data;
  *length = b->length;
}

static void set_options(git_fetch_options *options) {
  options->proxy_opts.type = GIT_PROXY_AUTO;
}

static int connect_remote(git_remote *remote, const git_fetch_options *options) {
  git_remote_connect_options connect = GIT_REMOTE_CONNECT_OPTIONS_INIT;
  connect.proxy_opts = options->proxy_opts;
  return git_remote_connect_ext(remote, GIT_DIRECTION_FETCH, &connect);
}

/* A bare clone whose branches are the remote's, as git clone --bare leaves
   it once its fetch refspec follows the heads; libgit2's own bare clone has
   only the default branch. */
int tg_clone(const char *url, const char *path) {
  git_repository *repo = NULL;
  git_remote *remote = NULL;
  git_buf head = GIT_BUF_INIT;
  git_fetch_options options = GIT_FETCH_OPTIONS_INIT;
  int status = -1;
  set_options(&options);
  options.download_tags = GIT_REMOTE_DOWNLOAD_TAGS_ALL;
  if (git_repository_init(&repo, path, 1) < 0) { fail("init"); goto done; }
  if (git_remote_create_with_fetchspec(&remote, repo, "origin", url, HEADS) < 0) { fail("remote"); goto done; }
  if (connect_remote(remote, &options) < 0) { fail("connect"); goto done; }
  int found = git_remote_default_branch(&head, remote);
  if (found < 0 && found != GIT_ENOTFOUND) { fail("default branch"); goto done; }
  if (git_remote_fetch(remote, NULL, &options, NULL) < 0) { fail("fetch"); goto done; }
  if (found == 0 && git_repository_set_head(repo, head.ptr) < 0) { fail("head"); goto done; }
  status = 0;
done:
  git_buf_dispose(&head);
  git_remote_free(remote);
  git_repository_free(repo);
  return status;
}

int tg_init_repository(const char *path, const char *url, int bare) {
  git_repository *repo = NULL;
  git_remote *remote = NULL;
  int status = -1;
  if (git_repository_init(&repo, path, bare) < 0) { fail("init"); goto done; }
  if (git_remote_create_with_fetchspec(&remote, repo, "origin", url, HEADS) < 0) { fail("remote"); goto done; }
  status = 0;
done:
  git_remote_free(remote);
  git_repository_free(repo);
  return status;
}

int tg_fetch(const char *path, const char *refspec, int depth, int unshallow) {
  git_repository *repo = NULL;
  git_remote *remote = NULL;
  git_fetch_options options = GIT_FETCH_OPTIONS_INIT;
  int status = -1;
  set_options(&options);
  options.depth = depth;
  options.prune = refspec ? GIT_FETCH_NO_PRUNE : GIT_FETCH_PRUNE;
  /* A commit may be reachable from a tag alone, but a fetch of one commit
     wants nothing else. */
  options.download_tags = depth == 1 ? GIT_REMOTE_DOWNLOAD_TAGS_NONE : GIT_REMOTE_DOWNLOAD_TAGS_ALL;
  if (git_repository_open(&repo, path) < 0) { fail("open"); goto done; }
  if (unshallow && git_repository_is_shallow(repo)) options.depth = GIT_FETCH_DEPTH_UNSHALLOW;
  if (git_remote_lookup(&remote, repo, "origin") < 0) { fail("remote"); goto done; }
  char *refspecs[] = {(char *)refspec};
  git_strarray array = {refspecs, 1};
  if (git_remote_fetch(remote, refspec ? &array : NULL, &options, NULL) < 0) { fail("fetch"); goto done; }
  status = 0;
done:
  git_remote_free(remote);
  git_repository_free(repo);
  return status;
}

int tg_is_shallow(const char *path) {
  git_repository *repo = NULL;
  if (git_repository_open(&repo, path) < 0) return fail("open");
  int shallow = git_repository_is_shallow(repo);
  git_repository_free(repo);
  return shallow;
}

static int open_revision(const char *path, const char *revision, git_repository **repo, git_object **object) {
  if (git_repository_open(repo, path) < 0) return fail("open");
  if (git_revparse_single(object, *repo, revision) < 0) {
    fail(revision);
    git_repository_free(*repo);
    *repo = NULL;
    return 1;
  }
  return 0;
}

/* The id of the tree entry at revision:path, whose object need not be here:
   a submodule's commit is in another repository. */
static int resolve_path(git_repository *repo, const char *revision, const char *colon, git_oid *id) {
  git_object *object = NULL, *tree = NULL;
  git_tree_entry *entry = NULL;
  char *commit = strndup(revision, colon - revision);
  int status = 1;
  if (commit != NULL && git_revparse_single(&object, repo, commit) == 0 &&
      git_object_peel(&tree, object, GIT_OBJECT_TREE) == 0 &&
      git_tree_entry_bypath(&entry, (git_tree *)tree, colon + 1) == 0) {
    git_oid_cpy(id, git_tree_entry_id(entry));
    status = 0;
  } else {
    fail(revision);
  }
  git_tree_entry_free(entry);
  git_object_free(tree);
  git_object_free(object);
  free(commit);
  return status;
}

/* hex holds GIT_OID_SHA1_HEXSIZE + 1 bytes. */
int tg_resolve(const char *path, const char *revision, char *hex) {
  git_repository *repo = NULL;
  git_object *object = NULL;
  git_oid id;
  int status;
  const char *colon = strchr(revision, ':');
  if (colon != NULL && colon[1] != '\0') {
    if (git_repository_open(&repo, path) < 0) return fail("open");
    status = resolve_path(repo, revision, colon, &id);
  } else {
    status = open_revision(path, revision, &repo, &object);
    if (status == 0) git_oid_cpy(&id, git_object_id(object));
  }
  if (status == 0) git_oid_tostr(hex, GIT_OID_SHA1_HEXSIZE + 1, &id);
  git_object_free(object);
  git_repository_free(repo);
  return status;
}

int tg_blob(const char *path, const char *revision, char **data, size_t *length) {
  git_repository *repo = NULL;
  git_object *object = NULL;
  int status = open_revision(path, revision, &repo, &object);
  if (status != 0) goto done;
  if (git_object_type(object) != GIT_OBJECT_BLOB) {
    status = 1;
    goto done;
  }
  *length = git_blob_rawsize((git_blob *)object);
  *data = malloc(*length ? *length : 1);
  if (*data == NULL) {
    snprintf(message, sizeof message, "out of memory");
    status = -1;
    goto done;
  }
  memcpy(*data, git_blob_rawcontent((git_blob *)object), *length);
done:
  git_object_free(object);
  git_repository_free(repo);
  return status;
}

struct listing {
  struct buffer *records;
  const char *folder;
};

static int list_entry(const char *root, const git_tree_entry *entry, void *payload) {
  struct listing *listing = payload;
  char hex[GIT_OID_SHA1_HEXSIZE + 1];
  git_oid_tostr(hex, sizeof hex, git_tree_entry_id(entry));
  char *record;
  if (asprintf(&record, "%s %s %s/%s%s", git_object_type2string(git_tree_entry_type(entry)), hex,
               listing->folder, root, git_tree_entry_name(entry)) < 0)
    return -1;
  int status = add(listing->records, record);
  free(record);
  return status;
}

/* Nothing where the commit has no such folder, as git ls-tree says. */
int tg_list_tree(const char *path, const char *commit, const char *folder, char **data, size_t *length) {
  git_repository *repo = NULL;
  git_object *object = NULL;
  struct buffer records = {0};
  struct listing listing = {&records, folder};
  char *revision = NULL;
  int status = -1;
  if (git_repository_open(&repo, path) < 0) { fail("open"); goto done; }
  if (asprintf(&revision, "%s^{tree}", commit) < 0) goto done;
  if (git_revparse_single(&object, repo, revision) < 0) { fail(commit); goto done; }
  git_object_free(object);
  object = NULL;
  free(revision);
  if (asprintf(&revision, "%s:%s", commit, folder) < 0) goto done;
  if (git_revparse_single(&object, repo, revision) == 0 && git_object_type(object) == GIT_OBJECT_TREE &&
      git_tree_walk((git_tree *)object, GIT_TREEWALK_PRE, list_entry, &listing) < 0) {
    fail("walk");
    goto done;
  }
  status = 0;
done:
  free(revision);
  git_object_free(object);
  git_repository_free(repo);
  give(&records, data, length);
  return status;
}

int tg_is_ancestor(const char *path, const char *ancestor, const char *commit) {
  git_repository *repo = NULL;
  git_object *a = NULL, *c = NULL;
  int answer = 0;
  if (git_repository_open(&repo, path) < 0) return fail("open");
  if (git_revparse_single(&a, repo, ancestor) == 0 && git_revparse_single(&c, repo, commit) == 0)
    answer = git_oid_equal(git_object_id(a), git_object_id(c)) ||
             git_graph_descendant_of(repo, git_object_id(c), git_object_id(a)) == 1;
  git_object_free(a);
  git_object_free(c);
  git_repository_free(repo);
  return answer;
}

struct queued {
  git_commit *commit;
  struct queued *next;
};

static int enqueue(struct queued **queue, git_commit *commit) {
  struct queued *entry = malloc(sizeof *entry);
  if (entry == NULL) return -1;
  while (*queue && git_commit_time((*queue)->commit) >= git_commit_time(commit)) queue = &(*queue)->next;
  entry->commit = commit;
  entry->next = *queue;
  *queue = entry;
  return 0;
}

static git_oid folder_id(git_commit *commit, const char *folder) {
  git_oid id;
  memset(&id, 0, sizeof id);
  git_tree *tree = NULL;
  git_tree_entry *entry = NULL;
  if (git_commit_tree(&tree, commit) == 0 && git_tree_entry_bypath(&entry, tree, folder) == 0)
    git_oid_cpy(&id, git_tree_entry_id(entry));
  git_tree_entry_free(entry);
  git_tree_free(tree);
  return id;
}

static int seen_before(git_oid **seen, size_t *count, const git_oid *id) {
  for (size_t i = 0; i < *count; i++)
    if (git_oid_equal(&(*seen)[i], id)) return 1;
  if ((*count & (*count + 1)) == 0) {
    git_oid *grown = realloc(*seen, (*count * 2 + 1) * sizeof **seen);
    if (grown == NULL) return 1;
    *seen = grown;
  }
  git_oid_cpy(&(*seen)[(*count)++], id);
  return 0;
}

/* As git log -- folder: a commit that leaves the folder as one of its
   parents had it is not listed, and only that parent is followed. A NULL
   folder lists every commit. */
int tg_log(const char *path, const char *commit, const char *folder, char **data, size_t *length) {
  git_repository *repo = NULL;
  git_object *start = NULL;
  struct queued *queue = NULL;
  struct buffer records = {0};
  git_oid *seen = NULL, zero;
  size_t count = 0;
  char *revision = NULL;
  int status = -1;
  memset(&zero, 0, sizeof zero);
  if (git_repository_open(&repo, path) < 0) { fail("open"); goto done; }
  if (asprintf(&revision, "%s^{commit}", commit) < 0) goto done;
  if (git_revparse_single(&start, repo, revision) < 0) { fail(commit); goto done; }
  seen_before(&seen, &count, git_object_id(start));
  if (enqueue(&queue, (git_commit *)start) < 0) goto done;
  start = NULL;
  while (queue) {
    struct queued *head = queue;
    git_commit *current = head->commit;
    queue = head->next;
    free(head);
    unsigned int parents = git_commit_parentcount(current);
    git_oid own = folder ? folder_id(current, folder) : zero;
    int same = -1;
    for (unsigned int i = 0; folder && i < parents && same < 0; i++) {
      git_commit *parent = NULL;
      if (git_commit_parent(&parent, current, i) == 0) {
        git_oid other = folder_id(parent, folder);
        if (git_oid_equal(&own, &other)) same = i;
      }
      git_commit_free(parent);
    }
    if (same < 0 && !(folder && parents == 0 && git_oid_equal(&own, &zero))) {
      char hex[GIT_OID_SHA1_HEXSIZE + 1];
      git_oid_tostr(hex, sizeof hex, git_commit_id(current));
      const char *summary = git_commit_summary(current);
      char *record;
      if (asprintf(&record, "%s %s", hex, summary ? summary : "") < 0 || add(&records, record) < 0) {
        git_commit_free(current);
        goto done;
      }
      free(record);
    }
    for (unsigned int i = 0; i < parents; i++) {
      git_commit *parent = NULL;
      if (same >= 0 && i != (unsigned int)same) continue;
      /* A shallow clone ends where its parents are missing. */
      if (git_commit_parent(&parent, current, i) != 0) continue;
      if (seen_before(&seen, &count, git_commit_id(parent)) || enqueue(&queue, parent) < 0)
        git_commit_free(parent);
    }
    git_commit_free(current);
  }
  status = 0;
done:
  while (queue) {
    struct queued *head = queue;
    queue = head->next;
    git_commit_free(head->commit);
    free(head);
  }
  free(seen);
  free(revision);
  git_object_free(start);
  git_repository_free(repo);
  give(&records, data, length);
  return status;
}

struct modes {
  mode_t file, executable, folder;
};

static int write_blob(git_repository *repo, const git_tree_entry *entry, const char *path, mode_t mode) {
  git_blob *blob = NULL;
  int status = -1;
  if (git_blob_lookup(&blob, repo, git_tree_entry_id(entry)) < 0) return fail(path);
  const char *content = git_blob_rawcontent(blob);
  size_t size = git_blob_rawsize(blob);
  if (git_tree_entry_filemode(entry) == GIT_FILEMODE_LINK) {
    char *target = strndup(content, size);
    if (target == NULL || symlink(target, path) != 0)
      fail_errno("cannot make the link", path);
    else
      status = 0;
    free(target);
  } else {
    int fd = open(path, O_WRONLY | O_CREAT | O_EXCL | O_NOFOLLOW | O_CLOEXEC, mode);
    if (fd < 0) {
      fail_errno("cannot make", path);
    } else {
      size_t written = 0;
      while (written < size) {
        ssize_t n = write(fd, content + written, size - written);
        if (n < 0 && errno == EINTR) continue;
        if (n < 0) break;
        written += n;
      }
      if (close(fd) == 0 && written == size)
        status = 0;
      else
        fail_errno("cannot write", path);
    }
  }
  git_blob_free(blob);
  return status;
}

/* Nothing in folder may be there already, so no entry is written through a
   link the tree made, or a second entry of one name. */
static int write_tree(git_repository *repo, const git_tree *tree, const char *folder, const struct modes *modes) {
  size_t n = git_tree_entrycount(tree);
  for (size_t i = 0; i < n; i++) {
    const git_tree_entry *entry = git_tree_entry_byindex(tree, i);
    const char *name = git_tree_entry_name(entry);
    if (!strcmp(name, "") || !strcmp(name, ".") || !strcmp(name, "..") || strchr(name, '/') ||
        !strcasecmp(name, ".git")) {
      snprintf(message, sizeof message, "a file named %s cannot be taken from a repository", name);
      return -1;
    }
    char *path;
    if (asprintf(&path, "%s/%s", folder, name) < 0) return -1;
    int status = 0;
    git_filemode_t mode = git_tree_entry_filemode(entry);
    if (mode == GIT_FILEMODE_TREE || mode == GIT_FILEMODE_COMMIT) {
      /* A submodule is an empty folder until it is taken. */
      if (mkdir(path, modes->folder) != 0) status = fail_errno("cannot make", path);
      if (status == 0 && mode == GIT_FILEMODE_TREE) {
        git_tree *inner = NULL;
        status = git_tree_lookup(&inner, repo, git_tree_entry_id(entry)) < 0 ? fail(path)
                                                                              : write_tree(repo, inner, path, modes);
        git_tree_free(inner);
      }
    } else {
      status = write_blob(repo, entry, path, mode == GIT_FILEMODE_BLOB_EXECUTABLE ? modes->executable : modes->file);
    }
    free(path);
    if (status != 0) return status;
  }
  return 0;
}

static int write_revision(git_repository *repo, const char *revision, const char *folder, const struct modes *modes) {
  git_object *object = NULL, *tree = NULL;
  int status = -1;
  if (git_revparse_single(&object, repo, revision) < 0) { fail(revision); goto done; }
  if (git_object_peel(&tree, object, GIT_OBJECT_TREE) < 0) { fail(revision); goto done; }
  status = write_tree(repo, (git_tree *)tree, folder, modes);
done:
  git_object_free(tree);
  git_object_free(object);
  return status;
}

/* The files and modes of git archive unpacked by tar. */
int tg_extract(const char *path, const char *revision, const char *folder) {
  static const struct modes modes = {0664, 0775, 0775};
  git_repository *repo = NULL;
  if (git_repository_open(&repo, path) < 0) return fail("open");
  int status = write_revision(repo, revision, folder, &modes);
  git_repository_free(repo);
  return status;
}

#ifdef __APPLE__
#define st_mtim st_mtimespec
#define st_ctim st_ctimespec
#endif

/* Writes the index with what lstat says of each file, without which a
   checkout would read and hash every file to tell whether it changed. */
static int write_index(git_repository *repo, git_index *index) {
  size_t n = git_index_entrycount(index);
  for (size_t i = 0; i < n; i++) {
    git_index_entry entry = *git_index_get_byindex(index, i);
    if (entry.mode == GIT_FILEMODE_COMMIT) continue;
    char *path;
    struct stat st;
    if (asprintf(&path, "%s%s", git_repository_workdir(repo), entry.path) < 0) return -1;
    if (lstat(path, &st) != 0) {
      fail_errno("cannot read", path);
      free(path);
      return -1;
    }
    free(path);
    entry.ctime.seconds = st.st_ctim.tv_sec;
    entry.ctime.nanoseconds = st.st_ctim.tv_nsec;
    entry.mtime.seconds = st.st_mtim.tv_sec;
    entry.mtime.nanoseconds = st.st_mtim.tv_nsec;
    entry.dev = st.st_dev;
    entry.ino = st.st_ino;
    entry.uid = st.st_uid;
    entry.gid = st.st_gid;
    entry.file_size = st.st_size;
    if (git_index_add(index, &entry) < 0) return fail("index");
  }
  return git_index_write(index) < 0 ? fail("index") : 0;
}

static int detach_and_write(git_repository *repo, const char *commit) {
  static const struct modes modes = {0666, 0777, 0777};
  git_object *object = NULL, *tree = NULL;
  git_index *index = NULL;
  int status = -1;
  if (git_revparse_single(&object, repo, commit) < 0) { fail(commit); goto done; }
  if (git_object_peel(&tree, object, GIT_OBJECT_TREE) < 0) { fail(commit); goto done; }
  if (git_repository_set_head_detached(repo, git_object_id(object)) < 0) { fail("head"); goto done; }
  if (write_tree(repo, (git_tree *)tree, git_repository_workdir(repo), &modes) != 0) goto done;
  if (git_repository_index(&index, repo) < 0 || git_index_read_tree(index, (git_tree *)tree) < 0) {
    fail("index");
    goto done;
  }
  status = write_index(repo, index);
done:
  git_index_free(index);
  git_object_free(tree);
  git_object_free(object);
  return status;
}

int tg_clone_checkout(const char *bare, const char *folder, const char *url, const char *commit) {
  git_repository *repo = NULL;
  git_clone_options options = GIT_CLONE_OPTIONS_INIT;
  options.checkout_opts.checkout_strategy = GIT_CHECKOUT_NONE;
  int status = -1;
  if (git_clone(&repo, bare, folder, &options) < 0) { fail("clone"); goto done; }
  if (git_remote_set_url(repo, "origin", url) < 0) { fail("remote"); goto done; }
  status = detach_and_write(repo, commit);
done:
  git_repository_free(repo);
  return status;
}

int tg_restore(const char *folder, const char *commit) {
  git_repository *repo = NULL;
  git_object *object = NULL;
  git_checkout_options options = GIT_CHECKOUT_OPTIONS_INIT;
  options.checkout_strategy = GIT_CHECKOUT_FORCE | GIT_CHECKOUT_RECREATE_MISSING |
                              GIT_CHECKOUT_REMOVE_UNTRACKED | GIT_CHECKOUT_REMOVE_IGNORED;
  int status = -1;
  if (git_repository_open(&repo, folder) < 0) { fail("open"); goto done; }
  if (git_revparse_single(&object, repo, commit) < 0) { fail(commit); goto done; }
  if (git_repository_set_head_detached(repo, git_object_id(object)) < 0) { fail("head"); goto done; }
  if (git_checkout_tree(repo, object, &options) < 0) { fail("checkout"); goto done; }
  status = 0;
done:
  git_object_free(object);
  git_repository_free(repo);
  return status;
}

int tg_checkout(const char *folder, const char *commit) {
  git_repository *repo = NULL;
  if (git_repository_open(&repo, folder) < 0) return fail("open");
  int status = detach_and_write(repo, commit);
  git_repository_free(repo);
  return status;
}

/* .gitmodules of the commit, as records of a path then its url. Only its
   absence means no submodules, since a folder filled without them would be
   taken for whole. */
int tg_submodules(const char *path, const char *commit, char **data, size_t *length) {
  git_repository *repo = NULL;
  git_object *object = NULL;
  git_config *config = NULL;
  git_config_backend *backend = NULL;
  git_config_iterator *paths = NULL;
  git_config_entry *entry;
  struct buffer records = {0};
  char *revision = NULL;
  int status = -1, found;
  if (git_repository_open(&repo, path) < 0) { fail("open"); goto done; }
  if (asprintf(&revision, "%s:.gitmodules", commit) < 0) goto done;
  found = git_revparse_single(&object, repo, revision);
  if (found == GIT_ENOTFOUND) {
    status = 0;
    goto done;
  }
  if (found < 0) { fail(".gitmodules"); goto done; }
  if (git_object_type(object) != GIT_OBJECT_BLOB) {
    snprintf(message, sizeof message, ".gitmodules is not a file");
    goto done;
  }
  if (git_config_new(&config) < 0 ||
      git_config_backend_from_string(&backend, git_blob_rawcontent((git_blob *)object),
                                     git_blob_rawsize((git_blob *)object), NULL) < 0) {
    fail(".gitmodules");
    goto done;
  }
  if (git_config_add_backend(config, backend, GIT_CONFIG_LEVEL_LOCAL, NULL, 0) < 0) {
    fail(".gitmodules");
    backend->free(backend);
    goto done;
  }
  if (git_config_iterator_glob_new(&paths, config, "^submodule\\..*\\.path$") < 0) { fail(".gitmodules"); goto done; }
  while ((found = git_config_next(&entry, paths)) == 0) {
    char *key = NULL;
    git_buf url = GIT_BUF_INIT;
    if (asprintf(&key, "%.*s.url", (int)(strlen(entry->name) - strlen(".path")), entry->name) < 0) goto done;
    int named = git_config_get_string_buf(&url, config, key);
    free(key);
    if (named < 0 && named != GIT_ENOTFOUND) { fail(".gitmodules"); goto done; }
    if (named == 0 && entry->value && (add(&records, entry->value) < 0 || add(&records, url.ptr) < 0)) {
      git_buf_dispose(&url);
      goto done;
    }
    git_buf_dispose(&url);
  }
  if (found != GIT_ITEROVER) { fail(".gitmodules"); goto done; }
  status = 0;
done:
  git_config_iterator_free(paths);
  git_config_free(config);
  free(revision);
  git_object_free(object);
  git_repository_free(repo);
  give(&records, data, length);
  return status;
}

/* 1 where the user's git configuration lets a library's submodule be taken
   from this machine. */
int tg_file_allowed(void) {
  git_config *config = NULL;
  git_buf value = GIT_BUF_INIT;
  if (git_config_open_default(&config) < 0) return fail("configuration");
  int found = git_config_get_string_buf(&value, config, "protocol.file.allow");
  if (found == GIT_ENOTFOUND) found = git_config_get_string_buf(&value, config, "protocol.allow");
  int allowed = found == 0 && !strcmp(value.ptr, "always");
  git_buf_dispose(&value);
  git_config_free(config);
  return allowed;
}

/* The working copy's submodules: the gitlinks of its index, as records of
   the commit then the path. */
int tg_gitlinks(const char *folder, char **data, size_t *length) {
  git_repository *repo = NULL;
  git_index *index = NULL;
  struct buffer records = {0};
  int status = -1;
  if (git_repository_open(&repo, folder) < 0) { fail("open"); goto done; }
  if (git_repository_index(&index, repo) < 0) { fail("index"); goto done; }
  size_t n = git_index_entrycount(index);
  for (size_t i = 0; i < n; i++) {
    const git_index_entry *entry = git_index_get_byindex(index, i);
    if (entry->mode != GIT_FILEMODE_COMMIT) continue;
    char hex[GIT_OID_SHA1_HEXSIZE + 1];
    git_oid_tostr(hex, sizeof hex, &entry->id);
    if (add(&records, hex) < 0 || add(&records, entry->path) < 0) goto done;
  }
  status = 0;
done:
  git_index_free(index);
  git_repository_free(repo);
  give(&records, data, length);
  return status;
}

int tg_origin(const char *folder, char **data, size_t *length) {
  git_repository *repo = NULL;
  git_remote *remote = NULL;
  struct buffer records = {0};
  int status = -1;
  if (git_repository_open(&repo, folder) < 0) { fail("open"); goto done; }
  if (git_remote_lookup(&remote, repo, "origin") < 0) { fail("remote"); goto done; }
  status = add(&records, git_remote_url(remote));
done:
  git_remote_free(remote);
  git_repository_free(repo);
  give(&records, data, length);
  return status;
}
