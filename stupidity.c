;; This buffer is for text that is not saved, and for Lisp evaluation.
;; To create a file, visit it with ‘C-x C-f’ and enter text in its buffer.

#include <stdint.h>
#include <stdbool.h>
#include <string.h>

#define WORLD_SHIFT 10                              // 1024x1024 world
#define CHUNK_SHIFT 4                               // 16x16 chunks (N = 16)
#define CHUNK_SIZE (1 << CHUNK_SHIFT)               // 16
#define CHUNK_MASK (CHUNK_SIZE - 1)                 // 0x0F (low bits for local x, y)

#define CHUNKS_PER_ROW_SHIFT (WORLD_SHIFT - CHUNK_SHIFT) // 6
#define CHUNKS_PER_ROW (1 << CHUNKS_PER_ROW_SHIFT)       // 64

#define MAX_ENTITIES 65536
#define EMPTY_TILE UINT32_MAX

typedef uint32_t EntityID;

typedef struct {
    uint16_t x;
    uint16_t y;
} ChunkCoord;

typedef struct {
    uint8_t x; // Use uint16_t if CHUNK_SIZE > 256
    uint8_t y;
} LocalCoord;

typedef struct {
    uint16_t x;
    uint16_t y;
    uint16_t chunk_slot; // Index inside active_tiles
    bool active;
} Entity;

typedef struct {
    // 1. SINGLE SOURCE OF TRUTH: N x N 2D spatial grid for this chunk
    EntityID tiles[CHUNK_SIZE][CHUNK_SIZE];

    // 2. DENSE ITERATION LIST: Stores local (x, y) coordinates (2 bytes each)
    LocalCoord active_tiles[CHUNK_SIZE * CHUNK_SIZE];
    uint16_t count;
} Chunk;

typedef struct {
    Chunk chunks[CHUNKS_PER_ROW][CHUNKS_PER_ROW];
    Entity entities[MAX_ENTITIES];
} World;

// ==========================================
// O(1) BITWISE 2D SPATIAL HELPERS
// ==========================================

static inline ChunkCoord get_chunk_coord(uint32_t x, uint32_t y) {
    return (ChunkCoord){
        .x = (uint16_t)(x >> CHUNK_SHIFT),
        .y = (uint16_t)(y >> CHUNK_SHIFT)
    };
}

static inline LocalCoord get_local_coord(uint32_t x, uint32_t y) {
    return (LocalCoord){
        .x = (uint8_t)(x & CHUNK_MASK),
        .y = (uint8_t)(y & CHUNK_MASK)
    };
}

// ==========================================
// SETUP & CRUD
// ==========================================

void world_init(World *w) {
    for (uint32_t cy = 0; cy < CHUNKS_PER_ROW; cy++) {
        for (uint32_t cx = 0; cx < CHUNKS_PER_ROW; cx++) {
            memset(w->chunks[cy][cx].tiles, 0xFF, sizeof(w->chunks[cy][cx].tiles));
            w->chunks[cy][cx].count = 0;
        }
    }
    memset(w->entities, 0, sizeof(w->entities));
}

// insert an entity id into a specific chunk
static inline void chunk_insert(World *w, ChunkCoord cc, LocalCoord lc, EntityID eid) {
    // get which chunk this `cc` is
    Chunk *c = &w->chunks[cc.y][cc.x];
    // set that coordinate in the chunk as occupied by `eid`
    c->tiles[lc.y][lc.x] = eid;

    // insert the chunk local coordinate that this entity will go in into this chunk

    // increment the number of entities in this chunk
    // use the pre-incremented entities number as the new `slot` to put this entity's new chunk local coordinate in
    uint16_t slot = c->count++;
    // add this chunk local coordinate into the chunk's active coordinates into a specific `slot` in this chunk's `active_tiles`
    c->active_tiles[slot] = lc;
    // assign the entity's chunk_slot to be this chunk's `active_tiles` `slot`
    w->entities[eid].chunk_slot = slot;
}

// remove an entity id from a specific chunk
static inline void chunk_remove(World *w, ChunkCoord cc, LocalCoord lc, EntityID eid) {
    // get which chunk this `cc` is
    Chunk *c = &w->chunks[cc.y][cc.x];
    // set that coordinate in the chunk as non-occupied
    c->tiles[lc.y][lc.x] = EMPTY_TILE;

    // pop-and-swap out the chunk local coordinate from the chunk that this entity was in

    // decrement the number of entities in this chunk
    // use the decremented entities number as the last `slot` index of this chunk's `active_tiles` (to possibly swap with)
    uint16_t last_slot = --c->count;
    // get the previous chunk `active_tiles` `slot` of the chunk that contains this entity
    uint16_t slot = w->entities[eid].chunk_slot;

    // if the `slot` this entity was in wasn't already the last `slot` index of its chunk
    if (slot != last_slot) {
        // get the chunk local coordinate that the last `slot`'s entity was in
        LocalCoord moved_lc = c->active_tiles[last_slot];
        // swap this entity's chunk local coordinate `slot` with that last entity's chunk local coordinate
        c->active_tiles[slot] = moved_lc;

        // synchronize the last `slot`'s entity's chunk slot property to be the new `slot`
        EntityID moved_eid = c->tiles[moved_lc.y][moved_lc.x];
        w->entities[moved_eid].chunk_slot = slot;
    }
}

// inserting an entity into the world at global coordinates
bool world_spawn(World *w, EntityID eid, uint16_t x, uint16_t y) {
    ChunkCoord cc = get_chunk_coord(x, y);
    LocalCoord lc = get_local_coord(x, y);

    if (w->chunks[cc.y][cc.x].tiles[lc.y][lc.x] != EMPTY_TILE) {
        return false;
    }

    w->entities[eid] = (Entity){
        .x = x,
        .y = y,
        .active = true
    };
    chunk_insert(w, cc, lc, eid);
    return true;
}

// removing an entity from the world at global coordinates
void world_despawn(World *w, EntityID eid) {
    Entity *e = &w->entities[eid];
    if (!e->active) {
        return;
    }

    chunk_remove(w, get_chunk_coord(e->x, e->y), get_local_coord(e->x, e->y), eid);
    e->active = false;
}

// move an entity to a new global coordinate (can be within the same chunk or a different chunk)
bool world_move(World *w, EntityID eid, uint16_t new_x, uint16_t new_y) {
    ChunkCoord new_cc = get_chunk_coord(new_x, new_y);
    LocalCoord new_lc = get_local_coord(new_x, new_y);

    if (w->chunks[new_cc.y][new_cc.x].tiles[new_lc.y][new_lc.x] != EMPTY_TILE) {
        return false;
    }

    Entity *e = &w->entities[eid];
    ChunkCoord old_cc = get_chunk_coord(e->x, e->y);
    LocalCoord old_lc = get_local_coord(e->x, e->y);

    // same chunk movement:
    //   change the chunk's tile status
    //   update the chunk local coordinate at the chunk `slot` of this entity
    if (old_cc.x == new_cc.x && old_cc.y == new_cc.y) {
        // Fast path: Update 2D tile grid and the coordinate pair in active_tiles
        Chunk *c = &w->chunks[old_cc.y][old_cc.x];
        c->tiles[old_lc.y][old_lc.x] = EMPTY_TILE;
        c->tiles[new_lc.y][new_lc.x] = eid;
        c->active_tiles[e->chunk_slot] = new_lc;
    }
    // different chunk movement:
    //   remove from old chunk and place in new chunk (update both chunks' internals)
    else {
        chunk_remove(w, old_cc, old_lc, eid);
        chunk_insert(w, new_cc, new_lc, eid);
    }

    // update the entity's global coordinates
    e->x = new_x;
    e->y = new_y;
    return true;
}

// ==========================================
// FAST CHUNK ITERATION
// ==========================================

void update_chunk_entities(World *w, ChunkCoord cc) {
    const Chunk *c = &w->chunks[cc.y][cc.x];

    // for each chunk local coordinate from 0..<this-chunk's-entity-count> in this chunk's `active_tiles`:
    //   get the entity id at the chunk local coordinate and get the entity from that entity id
    //   do work on that entity...
    for (uint16_t i = 0; i < c->count; i++) {
        LocalCoord lc = c->active_tiles[i];
        EntityID eid = c->tiles[lc.y][lc.x]; // Single source of truth lookup
        Entity *e = &w->entities[eid];
        (void)e; // Update entity
    }
}
