#with open('input') as f: s = f.read().strip()
s='2333133121414131402'
n = [ord(i)-ord('0') for i in s]

def couples(lst, dummy=0):
    lst = lst + [dummy] if len(lst)%2 == 1 else lst
    return ((lst[i*2], lst[i*2+1])
            for i
            in range(len(lst)//2))


disk = sum(([('file', i), ('empty', j)] for (i, j) in couples(n)),
           start=[])

def compress(disk):
    target_idx = 0
    source_idx = len(disk)-1

    while True:
        while disk[target_idx][0] != 'empty':
            target_idx += 1
        while disk[source_idx][0] != 'file':
            source_idx -= 1

        if target_idx >= source_idx:
            break
        else:
            tmp = disk[source_idx]
            disk[source_idx] = disk[target_idx]
            disk[target_idx] = tmp


#disk = sum(([idx]*file_len + [None]*empty_len
#            for (idx, (file_len, empty_len))
#            in enumerate(couples(n))),
#           start=[])
#
# def compress(disk):
#     target_idx = 0
#     source_idx = len(disk)-1
# 
#     while True:
#         while disk[target_idx] is not None:
#             target_idx += 1
#         while disk[source_idx] is None:
#             source_idx -= 1
# 
#         if target_idx >= source_idx:
#             break
#         else:
#             tmp = disk[source_idx]
#             disk[source_idx] = disk[target_idx]
#             disk[target_idx] = tmp
# 
#     return disk
# sum(idx * file_id
#     for (idx, file_id)
#     in enumerate(compress(disk))
#     if file_id is not None)
